/* global cotonic, jQuery, z_editor_save, z_editor_remove, z_editor_add */
/* Survey authoring aids. The existing named inputs remain the source of truth. */
(function () {
    'use strict';

    const targetSelector = 'input.jump-target, input[name="blocks[].target"]';
    const normalize = text => text.toLocaleLowerCase().trim();
    let decoder;
    function plainText(text) {
        decoder ||= document.createElement('textarea');
        // Decode entities as text, never insert survey content into the live DOM.
        decoder.innerHTML = text.replace(/<[^>]*>/g, ' ');
        return decoder.value.replace(/\s+/g, ' ').trim();
    }
    const fieldValue = field => (field.id ? window.tinymce?.get(field.id)?.getContent() : undefined) ?? field.value;
    const matches = (entry, query) => normalize(entry.search).includes(normalize(query));
    const referencePages = (fields, pageNumber, pageLabel) => [...new Set(fields.map(pageNumber))]
        .sort((a, b) => a - b).map(page => pageLabel.replace('{n}', page)).join(', ');
    const isQuestionIdentifier = name => /^[A-Za-z][A-Za-z0-9_]*$/.test(name);
    const counts = entries => entries.reduce((result, entry) => {
        result.set(entry.name, (result.get(entry.name) || 0) + 1);
        return result;
    }, new Map());

    function destinations(entries) {
        return entries.filter(entry => entry.name
            && !['stop', 'submit'].includes(entry.name));
    }

    // Like survey navigation, references resolve to the first matching name.
    // List configured jumps, without evaluating their conditions.
    function incomingJumps(entries, jumps) {
        const incoming = new Map();
        const first = new Map();
        entries.forEach(entry => { if (!first.has(entry.name)) first.set(entry.name, entry); });
        jumps.forEach(jump => {
            const target = jump.target.trim();
            if (!target || ['stop', 'submit'].includes(target)) return;
            const entry = first.get(target);
            if (!entry) return;
            if (!incoming.has(entry)) incoming.set(entry, new Map());
            const pages = incoming.get(entry);
            if (!pages.has(jump.page)) pages.set(jump.page, jump);
        });
        return incoming;
    }

    // Index cached parser variables once, rather than scan every condition per question.
    function incomingConditions(conditions) {
        const incoming = new Map();
        conditions.forEach(condition => {
            (condition.variables || []).forEach(name => {
                if (!incoming.has(name)) incoming.set(name, new Map());
                const pages = incoming.get(name);
                if (!pages.has(condition.page)) pages.set(condition.page, condition);
            });
        });
        return incoming;
    }

    function deletionConditions(inputs, node, names, cache) {
        return inputs.filter(input => {
            if (node.contains(input) || !input.value.trim()) return false;
            const result = cache.get(input.value);
            // Unknown references are not evidence of no references. Warn conservatively
            // while validation is pending, unavailable, or reports an invalid expression.
            if (!result || !['ok', 'unconditional'].includes(result.status)) return true;
            return (result.variables || []).some(name => names.includes(name));
        });
    }

    function renamedJumpTargets(entries, node, oldName, newName, targets) {
        if (!oldName || oldName === newName || !newName
            || [oldName, newName].some(name => ['stop', 'submit'].includes(name))) return [];
        const previous = entries.find(entry => (entry.node === node ? oldName : entry.name) === oldName);
        const next = entries.find(entry => (entry.node === node ? newName : entry.name) === newName);
        // Never retarget another question's jumps or redirect them to a duplicate.
        if (previous?.node !== node || next?.node !== node) return [];
        return targets.filter(input => input.value.trim() === oldName);
    }

    // Replace root variable tokens only; preserve formatting and literal values.
    function renameCondition(expression, oldName, newName) {
        const keywords = ['in', 'not', 'or', 'and', 'xor', 'firstof', 'regroup',
            'templatetag', 'with', 'as', 'm', 'true', 'false', 'undefined'];
        if (!isQuestionIdentifier(oldName) || !isQuestionIdentifier(newName)
            || keywords.includes(oldName) || keywords.includes(newName)) return expression;
        // Encoded expressions and compound literals need the server parser's context.
        // Leave these untouched rather than risk changing a literal or map key.
        if (/[{}#]/.test(expression) || /&(?:#\w+|[A-Za-z]+);/.test(expression)) return expression;
        const tokens = expression.match(/"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|`(?:\\.|[^`\\])*`|[\p{L}\p{N}_]+|\s+|./gsu) || [];
        let previous = '';
        let quoted = false;
        const result = tokens.map(token => {
            if (/^\s+$/.test(token)) return token;
            // An unmatched quote makes the whole expression unsafe to rewrite.
            if (/^["'`]$/.test(token)) quoted = true;
            const replacement = token === oldName && previous !== '.' && previous !== '|'
                ? newName : token;
            previous = token;
            return replacement;
        }).join('');
        return quoted ? expression : result;
    }

    // Build routes from the current editor state without evaluating expressions.
    function flowRoutes(pages, entries) {
        const resolve = target => {
            if (['stop', 'submit'].includes(target)) return {terminal: target};
            const entry = entries.find(candidate => candidate.name === target);
            return {entry, page: entry?.page, issue: target ? targetIssue(entries, target) : 'missing'};
        };
        return pages.map((page, index) => {
            let unconditional = false;
            const rules = page.rules.map(rule => {
                const route = {...rule, kind: 'rule', ...resolve(rule.target), shadowed: unconditional};
                if (rule.target && !rule.condition) unconditional = true;
                return route;
            });
            const buttons = page.buttons.map(control => ({...control, kind: 'button', ...resolve(control.target)}));
            const fallback = unconditional ? [] : [{kind: 'next',
                ...(index + 1 < pages.length ? {page: index + 2} : {terminal: 'submit'})}];
            return [...buttons, ...rules, ...fallback];
        });
    }

    // Quote DOT strings, including backslashes, so survey text stays literal labels.
    const dotString = value => JSON.stringify(String(value));
    const shortLabel = value => value.length > 65 ? value.slice(0, 62) + '…' : value;
    function flowRouteLabel(route, page, text) {
        if (route.kind === 'button') return `${text.flowButton}: ${route.source?.name || text.unnamed}`;
        if (route.kind === 'rule') return route.condition || text.flowAlways;
        return page.rules.length ? text.flowOtherwise : text.flowNext;
    }

    function flowDot(pages, routes, text) {
        const lines = ['digraph survey {',
            'graph [rankdir=TB, bgcolor="transparent", nodesep=0.4, ranksep=0.7];',
            'node [shape=box, style="rounded,filled", fillcolor="#eaf6fc", color="#139bc4", fontname="Arial", fontsize=12];',
            'edge [fontname="Arial", fontsize=10, arrowsize=0.7];'];
        pages.forEach((page, index) => {
            const label = `${text.pageNr.replace('{n}', index + 1)}\n${shortLabel(page.entries.map(entry => entry.name || text.unnamed).join(', '))}`;
            const hasDisabled = page.entries.some(entry => entry.disabled);
            const questionLabel = entry => shortLabel(entry.name || text.unnamed).replace(/[\r\n]/g, ' ')
                + (entry.disabled ? ` [${text.disabled}]` : '');
            const detailed = `${text.pageNr.replace('{n}', index + 1)}\n${page.entries.map(questionLabel).join('\n')}`;
            lines.push(`p${index + 1} [id="flow-page-${index + 1}", label=${dotString(hasDisabled ? detailed : label)}];`);
        });
        const terminals = new Set();
        routes.forEach((edges, index) => edges.forEach((route, edgeIndex) => {
            const target = route.page ? `p${route.page}` : route.terminal || `missing_${index}_${edgeIndex}`;
            if (!route.page && !terminals.has(target)) {
                terminals.add(target);
                lines.push(`${target} [shape=oval, fillcolor="${route.terminal ? '#eef4e8' : '#fff3cd'}", label=${dotString(route.terminal ? text[route.terminal] : (route.target || text.clear) + '\n' + text.missing)}];`);
            }
            const disabled = route.kind === 'button' && route.source?.disabled;
            const label = flowRouteLabel(route, pages[index], text) + (disabled ? ` [${text.disabled}]` : '');
            const color = disabled ? '#888888' : route.issue || route.shadowed ? '#b87400' : route.kind === 'button' ? '#8054b3' : '#1685ad';
            const style = disabled ? 'dotted' : route.shadowed ? 'dotted' : route.kind === 'next' ? 'dashed' : 'solid';
            lines.push(`p${index + 1} -> ${target} [id="flow-edge-${index}-${edgeIndex}", label=${dotString(shortLabel(label))}, color="${color}", style="${style}", constraint=${route.page && route.page <= index + 1 ? 'false' : 'true'}];`);
        }));
        return lines.concat('}').join('\n');
    }

    let vizScript;
    function loadFlowViz(url) {
        if (typeof window.Viz === 'function') return Promise.resolve(window.Viz);
        if (!vizScript) {
            vizScript = new Promise((resolve, reject) => {
                const script = document.createElement('script');
                script.src = url;
                script.onload = () => typeof window.Viz === 'function' ? resolve(window.Viz) : reject(new Error('Viz unavailable'));
                script.onerror = () => { script.remove(); reject(new Error('Viz failed to load')); };
                document.head.append(script);
            }).catch(error => { vizScript = undefined; throw error; });
        }
        return vizScript;
    }

    function targetIssue(entries, name) {
        if (!name || ['stop', 'submit'].includes(name)) return null;
        const found = entries.filter(entry => entry.name === name);
        if (!found.length) return 'missing';
        if (found.length > 1) return 'ambiguous';
        return null;
    }

    // Pixels per second; a stationary pointer continues scrolling at the edge.
    function outlineScrollSpeed(rect, x, y) {
        if (x < rect.left || x > rect.right || y < rect.top || y > rect.bottom) return 0;
        const edge = Math.min(60, (rect.bottom - rect.top) / 3);
        if (edge <= 0) return 0;
        if (y < rect.top + edge) return -600 * (1 - (y - rect.top) / edge);
        if (y > rect.bottom - edge) return 600 * (1 - (rect.bottom - y) / edge);
        return 0;
    }

    function button(text, action) {
        const element = document.createElement('button');
        element.type = 'button';
        element.className = 'btn btn-default';
        element.textContent = text;
        element.addEventListener('click', action);
        return element;
    }

    function appendQuestionLabel(control, name, title) {
        const label = document.createElement('strong');
        label.className = 'survey-item-name';
        label.textContent = name;
        control.append(label);
        if (title) {
            const caption = document.createElement('span');
            caption.className = 'survey-item-caption';
            caption.textContent = title;
            control.append(caption);
        }
    }

    function ZSurveyEditorTools(root) {
        if (!root) return;
        const tools = root.querySelector('.survey-tools');
        const pages = root.querySelector('ol.pages');
        if (!tools || !pages) return;
        this.root = root;
        this.tools = tools;
        this.pages = pages;
        this.text = tools.dataset;
        this.cache = new Map();
        this.entries = [];
        this.questionNames = new WeakMap();
        this.collapsedPages = new WeakSet();
        this.manuallyExpandedPages = new WeakSet();
        this.closedPages = new WeakSet();
        this.dialogTemplate = tools.querySelector('.survey-destination-template');
        this.outlineSearch = tools.querySelector('#survey-outline-search');
        tools.hidden = false;
        root.classList.add('survey-with-tools');
        const layout = () => {
            cancelAnimationFrame(this.layoutFrame);
            this.layoutFrame = requestAnimationFrame(() => {
                this.resizeColumns();
                this.trackCurrentQuestion();
            });
        };
        window.addEventListener('resize', layout);
        window.visualViewport?.addEventListener('resize', layout);
        window.visualViewport?.addEventListener('scroll', layout);
        window.addEventListener('scroll', event => {
            if (!root.contains(event.target)) layout();
        }, {capture: true, passive: true});
        this.resizeObserver = new ResizeObserver(layout);
        // Opening a tab or loading an editor can move the survey without resizing it.
        // Observe its surrounding layout as well as the sticky header stack.
        for (let element = root; element; element = element.parentElement) {
            this.resizeObserver.observe(element);
        }
        document.querySelectorAll('.navbar-fixed-top, .edit-masthead, .edit-toolbar, #translation-tabs').forEach(header => {
            this.resizeObserver.observe(header);
        });
        jQuery(document).on('shown.bs.tab.surveyColumns', layout);
        pages.addEventListener('click', event => {
            // The whole blue bar opens and closes its page, except around Page actions.
            const header = event.target.closest('.survey-page-header');
            const toggle = event.target.closest('.survey-page-toggle')
                || (header && !event.target.closest('.options, a, button, input, select, textarea')
                    ? header.querySelector('.survey-page-toggle') : null);
            if (toggle) {
                const page = toggle.closest('.page');
                const before = toggle.getBoundingClientRect().top;
                const expand = page.classList.contains('survey-page-collapsed');
                if (expand) this.closedPages.delete(page);
                this.setQuestionPageExpanded(page, expand);
                layout();
                // Keep the clicked label under the mouse: closing a page whose header is stuck
                // at the top would otherwise move the header out of view.
                const shift = toggle.getBoundingClientRect().top - before;
                if (Math.abs(shift) > 1) this.scrollContainer.scrollBy({top: shift, behavior: 'instant'});
            }
        });
        // Delegate so cloned/new pages get the same menu actions.
        pages.addEventListener('click', event => {
            const control = event.target.closest('.survey-questions-expand-all, .survey-questions-collapse-all');
            if (!control) return;
            event.preventDefault();
            const expanded = control.classList.contains('survey-questions-expand-all');
            this.setQuestionPagesExpanded(expanded, control.closest('.page'));
            layout();
        });
        // The page options and jumps at the bottom of a page belong to that page.
        ['focusin', 'click'].forEach(type => pages.addEventListener(type, event =>
            this.pickQuestion(event.target.closest('.block, .page-jump, .page > .jumps'))));
        layout();

        this.outlineSearch.addEventListener('input', () => this.renderOutline());
        // The search field is folded away behind a search button next to Collapse.
        const searchBox = tools.querySelector('.survey-outline-search');
        const searchToggle = tools.querySelector('.survey-search-toggle');
        const setSearchOpen = open => {
            searchBox.hidden = !open;
            searchToggle.setAttribute('aria-expanded', String(open));
            searchToggle.classList.toggle('active', open);
            if (open) {
                this.outlineSearch.focus();
            } else {
                if (this.outlineSearch.value) {
                    this.outlineSearch.value = '';
                    this.renderOutline();
                }
                searchToggle.focus();
            }
        };
        searchToggle.addEventListener('click', () => setSearchOpen(searchBox.hidden));
        tools.querySelector('.survey-outline-search-close').addEventListener('click', () => setSearchOpen(false));
        this.outlineSearch.addEventListener('keydown', event => {
            if (event.key === 'Escape') {
                event.preventDefault();
                event.stopPropagation();
                setSearchOpen(false);
            }
        });
        tools.querySelector('.survey-show-flow').addEventListener('click', () => this.openFlow());
        this.setupOutlineRail();
        this.setupQuestionSearch();
        // The pages in the main frame, opened or closed all at once. Closing keeps the current
        // page in view.
        this.expandQuestionPages = () => {
            [...this.pages.children].forEach(page => this.setQuestionPageExpanded(page, true));
            layout();
        };
        this.collapseQuestionPages = () => {
            const anchor = this.currentNode?.isConnected && this.currentNode.closest('.page') || this.pages.children[0];
            if (!anchor) return;
            this.resizeColumns();
            const header = anchor.querySelector(':scope > .survey-page-header');
            const top = Math.max(this.viewable.top, header.getBoundingClientRect().top);
            [...this.pages.children].forEach(page => this.setQuestionPageExpanded(page, false));
            this.scrollContainer.scrollBy({top: anchor.getBoundingClientRect().top - top, behavior: 'instant'});
            layout();
        };
        // Expand and Collapse open or close all pages, in the outline and in the questions.
        this.tools.querySelector('.survey-expand-all').addEventListener('click', () => {
            this.setAllPagesExpanded(true);
            this.expandQuestionPages();
        });
        this.tools.querySelector('.survey-collapse-all').addEventListener('click', () => {
            this.setAllPagesExpanded(false);
            this.collapseQuestionPages();
        });
        // Search is not survey content, and Enter must not submit the resource form.
        ['input', 'change'].forEach(type => tools.addEventListener(type, event => event.stopPropagation()));
        tools.addEventListener('keydown', event => {
            if (event.key === 'Enter' && event.target.matches('input[type="search"]')) {
                event.preventDefault();
                event.stopPropagation();
            }
        });
        tools.querySelector('.survey-check').addEventListener('click', () => {
            this.cache = new Map();
            this.refresh();
        });
        pages.addEventListener('input', () => this.schedule());
        pages.addEventListener('change', event => {
            if (event.target.matches('input.block-name')) this.offerRenameJumps(event.target);
            this.confirmOptionCheck(event.target);
            this.schedule();
        });
        jQuery(pages).on('sortupdate', () => this.schedule());
        jQuery(pages).on('survey:reordered', (event, move) => this.offerMoveUndo(move));
        jQuery(root.closest('form')).on('z:editorChange.surveyTools', () => this.schedule());
        jQuery(document).on('shown.bs.tab.surveyTools', '.language-tabs a', () => this.schedule());

        // Observe structure only, ignoring TinyMCE and our own diagnostic elements.
        this.observer = new MutationObserver(records => {
            const structural = node => node.nodeType === 1 && (
                node.matches('.page, .block, .page-jump, .block-name, .survey-answer-option')
                || node.querySelector('.page, .block, .page-jump, .block-name, .survey-answer-option'));
            if (records.some(record => [...record.addedNodes, ...record.removedNodes].some(structural))) {
                this.schedule();
            }
        });
        this.observer.observe(pages, {childList: true, subtree: true});
        this.refresh();
    }

    ZSurveyEditorTools.prototype.schedule = function () {
        clearTimeout(this.timer);
        this.timer = setTimeout(() => this.refresh(), 250);
    };

    // Questions determine document height; only navigation is bounded by the viewport.
    ZSurveyEditorTools.prototype.resizeColumns = function () {
        if (!this.root.isConnected || !this.root.getClientRects().length) return;
        const viewport = window.visualViewport;
        let top = viewport?.offsetTop || 0;
        let bottom = top + (viewport?.height || window.innerHeight);
        let scrollportTop = 0;
        this.scrollContainer = window;
        for (let parent = this.root.parentElement; parent && parent !== document.body; parent = parent.parentElement) {
            if (/(auto|scroll)/.test(getComputedStyle(parent).overflowY)) {
                const rect = parent.getBoundingClientRect();
                scrollportTop = rect.top + parent.clientTop;
                top = Math.max(top, scrollportTop);
                bottom = Math.min(bottom, scrollportTop + parent.clientHeight);
                this.scrollContainer = parent;
                break;
            }
        }
        // Account for the admin bar, on a phone the page's own header, and wrapped sticky language tabs.
        document.querySelectorAll('.navbar-fixed-top, .edit-masthead, .edit-toolbar, #translation-tabs').forEach(header => {
            if (!header.getClientRects().length) return;
            const style = getComputedStyle(header);
            if (style.position === 'fixed' || style.position === 'sticky') {
                // Sticky language tabs inside the desktop editor start at the pane's top.
                const inset = style.position === 'sticky' && this.scrollContainer !== window
                    && this.scrollContainer.contains(header) ? scrollportTop : 0;
                top = Math.max(top, inset + (parseFloat(style.top) || 0) + header.getBoundingClientRect().height);
            }
        });
        // The measured header stack already includes the full sticky offset.
        // With the outline folded, the Questions bar sticks there too, with the page bars below it.
        const bar = this.questionBar?.getClientRects().length ? this.questionBar : null;
        const barSpace = bar ? bar.getBoundingClientRect().height + (parseFloat(getComputedStyle(bar).marginBottom) || 0) : 0;
        this.viewable = {top: top + barSpace, bottom};
        const height = Math.max(0, Math.floor(bottom - Math.max(top, this.root.getBoundingClientRect().top) - 16));
        // Sticky insets use scrollport coordinates; navigation uses viewport coordinates.
        // Frontend editor panels already start below their toolbar.
        const stickyTop = Math.max(0, top - scrollportTop);
        const values = {
            '--survey-outline-top': stickyTop + 'px',
            '--survey-page-bar-top': stickyTop + barSpace + 'px',
            '--survey-outline-height': height + 'px'
        };
        Object.entries(values).forEach(([name, value]) => {
            if (this.root.style.getPropertyValue(name) !== value) this.root.style.setProperty(name, value);
        });
        this.root.classList.toggle('survey-compact', this.root.clientWidth < 640);
    };

    // The outline can fold away; its icons then show in the Questions bar (remembered in this browser).
    ZSurveyEditorTools.prototype.setupOutlineRail = function () {
        const rail = this.root.querySelector('.survey-outline-rail');
        const collapse = this.tools.querySelector('.survey-outline-collapse');
        if (!rail || !collapse) return;
        this.questionBar = rail.closest('.survey-column-header');
        this.resizeObserver.observe(this.questionBar);
        // A phone has no outline: the questions take the whole screen, and the + opens the question types dialog.
        const phone = window.matchMedia('(max-width: 767.98px)');
        const setLayout = collapsed => {
            this.root.classList.toggle('survey-outline-collapsed', collapsed);
            rail.hidden = !collapsed;
        };
        const applyCollapsed = (collapsed, focus) => {
            setLayout(collapsed);
            collapse.setAttribute('aria-expanded', String(!collapsed));
            try { localStorage.setItem('survey-outline-collapsed', collapsed ? '1' : ''); } catch (_) { /* private mode */ }
            // The page bars stick below the Questions bar, which only shows with the outline folded.
            this.resizeColumns();
            (collapsed ? rail.querySelector('.survey-rail-open') : collapse)?.focus?.({preventScroll: true});
            if (focus) focus();
        };
        const setCollapsed = (collapsed, focus) => {
            if (phone.matches && !collapsed) return;
            this.endOutlineAnimation?.();
            const header = rail.closest('.survey-column-header');
            const scroll = this.root.querySelector('.survey-question-scroll');
            if (collapsed === this.root.classList.contains('survey-outline-collapsed') || !header || !scroll
                || window.matchMedia('(prefers-reduced-motion: reduce)').matches) {
                applyCollapsed(collapsed, focus);
                return;
            }
            // Positions relative to the editor, so they stay valid after scrolling.
            const measure = () => {
                const root = this.root.getBoundingClientRect();
                const position = element => {
                    const rect = element.getBoundingClientRect();
                    return {left: rect.left - root.left, top: rect.top - root.top, width: rect.width, height: rect.height};
                };
                // The header's own place, not where it sticks after scrolling.
                const headerTop = position(header.parentElement).top;
                return {width: root.width, tools: position(this.tools), header: {...position(header), top: headerTop}, scroll: position(scroll)};
            };
            const before = measure();
            if (!collapsed) {
                this.foldedOutline = before;
                let open;
                this.keepQuestionsInPlace(() => {
                    applyCollapsed(false, focus);
                    open = measure();
                    return this.outlineStacked(open) ? undefined : open.scroll.top - before.scroll.top;
                });
                this.animateOutline(open, before, false);
                return;
            }
            // The page stays in the open layout until the outline has moved away. Measuring the
            // folded layout is slow in a long survey, so use the last one if the width is the same.
            if (this.foldedOutline?.width !== before.width) {
                const nav = this.tools.querySelector('.survey-outline');
                const navTop = nav.scrollTop;
                setLayout(true);
                this.foldedOutline = measure();
                setLayout(false);
                nav.scrollTop = navTop;
            }
            this.animateOutline(before, this.foldedOutline, true, () => applyCollapsed(true, focus));
        };
        collapse.addEventListener('click', () => setCollapsed(true));
        rail.querySelector('.survey-rail-open').addEventListener('click', () => setCollapsed(false));
        // The plus opens Add questions, or closes it when it is already open.
        const toggleDrawer = () => {
            if (phone.matches) {
                window.z_survey_editor?.question_pick();
                return;
            }
            const tab = document.getElementById('survey-drawer-tab');
            // Not the panel itself: that still shows while it closes.
            const open = tab?.getAttribute('aria-expanded') === 'true';
            document.getElementById(open ? 'survey-drawer-close' : 'survey-drawer-tab')?.click();
        };
        rail.querySelector('.survey-rail-add').addEventListener('click', toggleDrawer);
        this.tools.querySelector('.survey-add-questions')?.addEventListener('click', toggleDrawer);
        rail.querySelector('.survey-rail-expand').addEventListener('click', () => this.tools.querySelector('.survey-expand-all').click());
        rail.querySelector('.survey-rail-collapse').addEventListener('click', () => this.tools.querySelector('.survey-collapse-all').click());
        rail.querySelector('.survey-rail-flow').addEventListener('click', () => this.openFlow());
        // Opening the problems gives them a short yellow highlight; the alert on the outline's top
        // line closes them again when they are open.
        const openProblems = () => {
            const problems = this.tools.querySelector('.survey-problems');
            if (!problems) return;
            problems.open = true;
            problems.querySelector('summary')?.focus();
            problems.classList.remove('survey-problems-flash');
            void problems.offsetWidth; // restart the highlight
            problems.classList.add('survey-problems-flash');
        };
        this.tools.querySelector('.survey-problems')?.addEventListener('animationend',
            event => event.currentTarget.classList.remove('survey-problems-flash'));
        rail.querySelector('.survey-rail-problems').addEventListener('click', () => setCollapsed(false, openProblems));
        this.tools.querySelector('.survey-outline-problems')?.addEventListener('click', () => {
            const problems = this.tools.querySelector('.survey-problems');
            if (problems?.open) problems.open = false;
            else openProblems();
        });
        // Options: show or hide the grey options column of the questions (remembered in this browser).
        // The same button is in the Questions bar and, with the outline open, on the outline's top line.
        const optionsButtons = [rail.querySelector('.survey-rail-options'), this.tools.querySelector('.survey-outline-options')].filter(Boolean);
        const setOptionsHidden = hidden => {
            this.root.classList.toggle('survey-options-hidden', hidden);
            optionsButtons.forEach(button => button.setAttribute('aria-pressed', String(!hidden)));
            try { localStorage.setItem('survey-options-hidden', hidden ? '1' : ''); } catch (_) { /* private mode */ }
        };
        optionsButtons.forEach(button => button.addEventListener('click', () => {
            const show = this.root.classList.contains('survey-options-hidden');
            setOptionsHidden(!show);
            // Options that appear get a short yellow highlight.
            if (!show) return;
            clearTimeout(this.optionsFlashTimer);
            this.root.classList.remove('survey-options-flash');
            void this.root.offsetWidth; // restart the highlight
            this.root.classList.add('survey-options-flash');
            this.optionsFlashTimer = setTimeout(() => this.root.classList.remove('survey-options-flash'), 1500);
        }));
        try { if (localStorage.getItem('survey-options-hidden') === '1') setOptionsHidden(true); } catch (_) { /* private mode */ }
        // The outline starts folded away, unless it was opened last time in this browser.
        const restoreLayout = () => {
            let collapsed = true;
            try { collapsed = localStorage.getItem('survey-outline-collapsed') !== ''; } catch (_) { /* private mode */ }
            collapsed = collapsed || phone.matches;
            this.endOutlineAnimation?.();
            setLayout(collapsed);
            collapse.setAttribute('aria-expanded', String(!collapsed));
        };
        restoreLayout();
        // Turning a tablet or changing the window size: the stored choice stays.
        phone.addEventListener('change', () => {
            restoreLayout();
            this.resizeColumns();
        });
    };

    // With the outline folded, search goes through the questions themselves: it jumps to the first
    // match, and the arrows or Enter go to the other ones.
    ZSurveyEditorTools.prototype.setupQuestionSearch = function () {
        const toggle = this.root.querySelector('.survey-rail-search');
        const box = this.root.querySelector('.survey-question-search');
        if (!toggle || !box) return;
        const input = box.querySelector('input');
        const count = box.querySelector('.survey-question-search-count');
        const steps = [...box.querySelectorAll('.survey-question-search-step')];
        let current;
        let timer;
        // The search text of an entry starts with its page number, which is not in the question.
        const found = () => input.value.trim() ? this.entries.filter(entry => matches(
            {search: entry.search.slice(String(entry.page).length)}, input.value)) : [];
        const show = (entries, index) => {
            current = entries[index]?.node;
            count.textContent = input.value.trim() ? `${index + 1} / ${entries.length}` : '';
            steps.forEach(step => { step.disabled = entries.length < 2; });
            if (current) this.go(current);
            else this.pages.querySelector('.survey-current')?.classList.remove('survey-current');
        };
        const search = () => {
            clearTimeout(timer);
            timer = undefined;
            const entries = found();
            show(entries, entries.length ? 0 : -1);
        };
        const move = by => {
            if (timer) return search();
            const entries = found();
            if (!entries.length) return show(entries, -1);
            const index = entries.findIndex(entry => entry.node === current);
            show(entries, index < 0 ? 0 : (index + by + entries.length) % entries.length);
        };
        const setOpen = open => {
            clearTimeout(timer);
            timer = undefined;
            box.hidden = !open;
            toggle.setAttribute('aria-expanded', String(open));
            this.resizeColumns();
            if (open) {
                input.focus({preventScroll: true});
                return;
            }
            input.value = '';
            count.textContent = '';
            steps.forEach(step => { step.disabled = true; });
            toggle.focus({preventScroll: true});
        };
        toggle.addEventListener('click', () => setOpen(box.hidden));
        box.querySelector('.survey-question-search-close').addEventListener('click', () => setOpen(false));
        steps.forEach(step => step.addEventListener('click', () => move(Number(step.dataset.step))));
        input.addEventListener('input', () => {
            clearTimeout(timer);
            timer = setTimeout(search, 250);
        });
        // Search is not survey content, and Enter must not submit the resource form.
        ['input', 'change'].forEach(type => box.addEventListener(type, event => event.stopPropagation()));
        input.addEventListener('keydown', event => {
            if (event.key !== 'Enter' && event.key !== 'Escape') return;
            event.preventDefault();
            event.stopPropagation();
            if (event.key === 'Enter') move(event.shiftKey ? -1 : 1);
            else setOpen(false);
        });
    };

    // On a narrow screen the open outline is above the questions instead of next to them.
    ZSurveyEditorTools.prototype.outlineStacked = function (open) {
        return open.scroll.top >= open.tools.top + open.tools.height - 1;
    };

    // Change the layout around the questions. The change returns how far the questions in view may
    // move down; the page scrolls to correct any other shift. Without a number nothing scrolls.
    ZSurveyEditorTools.prototype.keepQuestionsInPlace = function (change) {
        const container = this.scrollContainer === window ? document.documentElement : this.scrollContainer;
        const viewTop = this.viewable?.top || 0;
        const anchor = [...this.pages.querySelectorAll('.survey-page-header, .block, .page-jump')].find(node => {
            const rect = node.getBoundingClientRect();
            return rect.height && rect.bottom > viewTop && !node.matches('.survey-page-header');
        });
        const top = anchor?.getBoundingClientRect().top;
        container.style.overflowAnchor = 'none';
        const shift = change();
        if (anchor && shift !== undefined) {
            container.scrollBy({top: anchor.getBoundingClientRect().top - top - shift, behavior: 'instant'});
        }
        requestAnimationFrame(() => { container.style.overflowAnchor = ''; });
    };

    // Opening: the Questions bar slides to the left while the questions make room, then the outline
    // expands from it. Closing is the same in reverse: first the outline folds up, with the
    // questions standing still, then the bar slides to the right. The open and folded arguments
    // hold the positions in both layouts; the page has the open layout while it moves.
    ZSurveyEditorTools.prototype.animateOutline = function (open, folded, closing, done) {
        const column = this.root.querySelector('.survey-question-column');
        const stacked = this.outlineStacked(open);
        // The bar sticks at the top. Only an outline above the questions can be scrolled out of
        // view, then it fades instead of turning into the bar.
        const barVisible = !stacked || this.root.getBoundingClientRect().top + folded.header.top >= (this.viewable?.top || 0) - 1;
        const dx = folded.scroll.left - open.scroll.left;
        // Above the questions (a narrow screen) the outline's own height already moves them.
        const dy = barVisible && !stacked ? folded.scroll.top - open.scroll.top : 0;
        const size = (width, height, opacity) => ({
            width: width + 'px', maxWidth: width + 'px', height: height + 'px', opacity
        });
        const barWidth = barVisible ? folded.header.width : open.tools.width;
        const middle = stacked ? 0 : 0.5;
        const options = {duration: 500, fill: 'both', direction: closing ? 'reverse' : 'normal'};
        const easing = 'ease-in-out';
        const animations = [
            this.tools.animate([
                {...size(barWidth, folded.header.height, barVisible ? 1 : 0), easing},
                {...size(open.tools.width, folded.header.height, 1), offset: middle, easing},
                size(open.tools.width, open.tools.height, 1)
            ], options),
            column.animate([
                {transform: `translate(${dx}px, ${dy}px)`, easing},
                {transform: 'translate(0, 0)', offset: middle},
                {transform: 'translate(0, 0)'}
            ], options)
        ];
        // Over the questions and their page bars. A class on the editor would restyle all questions.
        this.tools.style.zIndex = '6';
        const end = () => {
            if (this.endOutlineAnimation !== end) return;
            clearTimeout(timer);
            this.endOutlineAnimation = undefined;
            animations.forEach(animation => animation.cancel());
            this.tools.style.zIndex = '';
            if (!done) return;
            // The questions end where the animation left them, also when scrolled down.
            this.keepQuestionsInPlace(() => {
                done();
                return stacked ? (barVisible ? undefined : 0) : dy;
            });
        };
        this.endOutlineAnimation = end;
        // Wait for the animation itself, as it can start late in a long survey. The timer is for a
        // background tab, where animations stand still.
        const timer = setTimeout(end, options.duration + 1500);
        Promise.all(animations.map(animation => animation.finished)).then(end, () => {});
    };

    ZSurveyEditorTools.prototype.selectOutline = function (node) {
        if (!node) return;
        this.currentNode = node;
        const page = node.closest('.page');
        // The page header in the main frame shows the same selected state as the outline row.
        [...this.pages.children].forEach(item => item.classList.toggle('is-current', item === page));
        this.outlineButtons?.forEach((control, target) => {
            const active = target === node || target === page;
            control.classList.toggle('is-current', active);
            if (active) control.setAttribute('aria-current', 'true');
            else control.removeAttribute('aria-current');
        });
    };

    // Leave room for the sticky page header when following or navigating to questions.
    ZSurveyEditorTools.prototype.questionViewportTop = function (node) {
        const header = node.closest('.page')?.querySelector(':scope > .survey-page-header');
        return this.viewable.top + (header?.getBoundingClientRect().height || 0);
    };

    ZSurveyEditorTools.prototype.scrollPosition = function () {
        return this.scrollContainer === window ? window.scrollY : this.scrollContainer?.scrollTop || 0;
    };

    // The outline follows the question the user clicks or types in, also when another question is
    // higher in view. Scrolling away from it lets the outline follow the scroll position again.
    ZSurveyEditorTools.prototype.pickQuestion = function (node) {
        if (!node?.isConnected) return;
        this.pickedNode = node;
        this.pickedPosition = this.scrollPosition();
        this.markCurrent(node);
        this.selectOutline(node);
        if (node !== this.revealedPick) this.revealOutlineQuestion(node);
        this.revealedPick = node;
    };

    // The blue line around the question, jump or page options being edited.
    ZSurveyEditorTools.prototype.markCurrent = function (node) {
        const current = this.pages.querySelector('.survey-current');
        // A click in the options of a page keeps the line around the part that was opened there.
        if (current === node || (current && node.matches('.jumps') && node.contains(current))) return;
        current?.classList.remove('survey-current');
        if (!node.matches('.page, .jumps')) node.classList.add('survey-current');
    };

    ZSurveyEditorTools.prototype.trackCurrentQuestion = function () {
        const viewport = this.viewable;
        if (!viewport) return;
        const visible = node => {
            const rect = node.getBoundingClientRect();
            return rect.bottom > this.questionViewportTop(node) + 24 && rect.top < viewport.bottom;
        };
        if (this.pickedNode) {
            // While the page still scrolls to the picked question, that scrolling is not the user's.
            if (this.stopLanding) this.pickedPosition = this.scrollPosition();
            if (this.pickedNode.isConnected && (this.stopLanding || visible(this.pickedNode))
                && Math.abs(this.scrollPosition() - this.pickedPosition) <= 40) {
                this.selectOutline(this.pickedNode);
                return;
            }
            this.pickedNode = this.revealedPick = undefined;
        }
        const entry = this.entries.find(({node}) => visible(node));
        // When a page's options and jumps are the first thing in view (its questions scrolled away),
        // that page stays current; the next page only takes over once its own questions show.
        const options = [...this.pages.children]
            .map(page => page.querySelector(':scope > .jumps'))
            .find(jumps => jumps && visible(jumps));
        if (options && (!entry || (options.compareDocumentPosition(entry.node) & Node.DOCUMENT_POSITION_FOLLOWING))) {
            if (!entry || entry.node.closest('.page') !== options.closest('.page')) {
                this.selectOutline(options);
                return;
            }
        }
        if (entry) {
            this.selectOutline(entry.node);
            this.revealOutlineQuestion(entry.node);
        }
    };

    // Scroll only the navigation pane; never move the question being read.
    ZSurveyEditorTools.prototype.revealOutlineQuestion = function (node) {
        if (this.outlineDragging || this.outlineSearch.value.trim()) return;
        const control = this.outlineButtons.get(node);
        if (!control) return;
        const page = node.closest('.page');
        const previous = this.followedPage;
        if (previous && previous !== page && !this.manuallyExpandedPages.has(previous)) {
            this.setPageExpanded(previous, false, false);
        }
        this.followedPage = page;
        // A page closed by a click stays closed while scrolling past it.
        if (this.collapsedPages.has(page) && !this.closedPages.has(page)) this.setPageExpanded(page, true, false);
        const nav = this.tools.querySelector('.survey-outline');
        const viewport = nav.getBoundingClientRect();
        if (!nav.clientHeight) return;
        const rect = control.getBoundingClientRect();
        // A question must not end up under its page's sticky bar.
        const stickyBar = control.closest('.survey-outline-questions') ? control.closest('.survey-outline-page')
            ?.querySelector(':scope > .survey-outline-page-header')?.offsetHeight || 0 : 0;
        const top = viewport.top + nav.clientTop + 4 + stickyBar;
        const bottom = viewport.top + nav.clientTop + nav.clientHeight - 4;
        if (rect.top < top) nav.scrollTop += rect.top - top;
        else if (rect.bottom > bottom) nav.scrollTop += Math.min(rect.bottom - bottom, rect.top - top);
    };

    ZSurveyEditorTools.prototype.pageNumber = function (node) {
        return [...this.pages.children].indexOf(node.closest('.page')) + 1;
    };

    ZSurveyEditorTools.prototype.setQuestionPagesExpanded = function (expanded, anchor) {
        this.resizeColumns();
        const header = anchor.querySelector(':scope > .survey-page-header');
        const top = Math.max(this.viewable.top, header.getBoundingClientRect().top);
        [...this.pages.children].forEach(page => this.setQuestionPageExpanded(page, expanded));
        // Use the page's natural position: a sticky header's rectangle can stay
        // unchanged even though expanding earlier pages moved its content far away.
        this.scrollContainer.scrollBy({
            top: anchor.getBoundingClientRect().top - top,
            behavior: 'instant'
        });
        this.pickedNode = this.revealedPick = undefined;
        this.selectOutline(anchor);
        header.querySelector('.dropdown-toggle')?.focus({preventScroll: true});
    };

    // Hide content without disabling or recreating form fields or rich-text editors.
    ZSurveyEditorTools.prototype.setQuestionPageExpanded = function (page, expanded) {
        if (!page) return;
        page.classList.toggle('survey-page-collapsed', !expanded);
        const sections = [...page.children].filter(section => section.matches('.questions, .jumps'));
        sections.forEach(section => {
            section.id = page.id + (section.matches('.questions') ? '-questions' : '-jumps');
            section.hidden = !expanded;
        });
        const toggle = page.querySelector('.survey-page-toggle');
        toggle.setAttribute('aria-expanded', String(expanded));
        toggle.setAttribute('aria-controls', sections.map(section => section.id).join(' '));
    };

    ZSurveyEditorTools.prototype.refresh = function () {
        if (this.outlineDragging) { this.schedule(); return; }
        [...this.pages.children].forEach(page => {
            this.setQuestionPageExpanded(page, !page.classList.contains('survey-page-collapsed'));
        });
        const language = document.querySelector('#translation-tabs li.active[lang], .language-tabs li.active[lang]')?.getAttribute('lang');
        this.entries = [...this.pages.querySelectorAll('.question-list > .block')].map(node => {
            const name = node.querySelector('input.block-name')?.value || '';
            const fields = [...node.querySelectorAll('input[name], textarea[name]')]
                .filter(field => /blocks\[\]\.((prompt|body|title|explanation)(\$|$)|answers\[\]\.option)/.test(field.name));
            const captions = fields.filter(field => /\.(prompt|body|title)(\$|$)/.test(field.name));
            const caption = captions.find(field => field.name.endsWith('$' + language) && fieldValue(field))
                || captions.find(field => fieldValue(field));
            const title = plainText(caption ? fieldValue(caption) : '');
            const page = this.pageNumber(node);
            return {node, name, title: title.slice(0, 120), page,
                disabled: Boolean(node.querySelector('input[name="blocks[].is_disabled"]:checked')),
                search: [page, name, ...fields.map(field => plainText(fieldValue(field)))].join(' ')};
        });
        this.pages.querySelectorAll(targetSelector).forEach(input => this.enhanceTarget(input));
        this.pages.querySelectorAll('.page-jump').forEach(jump => this.jumpBuilder(jump));
        this.pages.querySelectorAll('.question-list > .block input.block-name').forEach(input => {
            if (!this.questionNames.has(input)) this.questionNames.set(input, input.value.trim());
        });
        this.renderIncomingJumps();
        this.renderOutline();
        this.renderProblems();
        this.validateConditions();
        if (this.dialog?.open) this.renderDestinations();
    };

    // "If [question] [comparison] [value] then [destination] [OK]" above a jump's Condition.
    // OK writes the Condition and Destination fields; the created query shows under the row.
    // The builder's own controls have no name, so they are never saved with the form.
    const JUMP_OPERATORS = [['==', '=', 'jumpBuilderIs'], ['!=', '≠', 'jumpBuilderIsNot'],
        ['<', '<', 'jumpBuilderLess'], ['<=', '≤', 'jumpBuilderAtMost'],
        ['>', '>', 'jumpBuilderMore'], ['>=', '≥', 'jumpBuilderAtLeast']];
    const NO_ANSWER_TYPES = ['header', 'text', 'survey_button', 'survey_page_break'];

    ZSurveyEditorTools.prototype.jumpBuilder = function (jump) {
        const details = jump.querySelector('.page-jump-details');
        const conditionInput = jump.querySelector('.jump-condition');
        const targetInput = jump.querySelector('.jump-target');
        if (!details || !conditionInput || !targetInput) return;
        let builder = details.querySelector(':scope > .survey-jump-builder');
        const page = jump.closest('.page');
        const pageIndex = [...this.pages.children].indexOf(page);
        const blockType = node => node.querySelector('input[name="blocks[].type"]')?.value || '';
        const questions = this.entries.filter(entry => entry.node.closest('.page') === page && entry.name
            && !NO_ANSWER_TYPES.includes(blockType(entry.node)));
        const destinations = [];
        [...this.pages.children].forEach((other, index) => {
            if (index <= pageIndex) return;
            const first = this.entries.find(entry => entry.node.closest('.page') === other && entry.name && !entry.disabled);
            if (first) destinations.push([first.name, `${this.pageLabel(index + 1)} · ${first.name}`]);
        });
        destinations.push(['submit', this.text.submit], ['stop', this.text.stop]);
        const destinationLabel = value => {
            const known = destinations.find(([name]) => name === value);
            if (known) return known[1];
            const entry = this.entries.find(candidate => candidate.name === value);
            return entry ? `${this.pageLabel(entry.page)} · ${value}` : value;
        };
        const fillSelect = (select, placeholder, items, keep) => {
            const value = keep ?? select.value;
            select.replaceChildren(new Option(placeholder, ''));
            items.forEach(([value, label]) => select.add(new Option(label, value)));
            if (value && ![...select.options].some(option => option.value === value)) {
                select.add(new Option(destinationLabel(value), value));
            }
            select.value = value || '';
        };
        const decode = value => {
            const textarea = document.createElement('textarea');
            textarea.innerHTML = value;
            return textarea.value;
        };
        if (!builder) {
            builder = document.createElement('div');
            builder.className = 'survey-jump-builder';
            const word = text => {
                const span = document.createElement('span');
                span.className = 'survey-jump-builder-word';
                span.textContent = text;
                return span;
            };
            const control = (tag, className, label) => {
                const element = document.createElement(tag);
                element.className = 'form-control nosubmit ' + className;
                element.setAttribute('aria-label', label);
                return element;
            };
            const question = control('select', 'survey-jump-builder-question', this.text.jumpBuilderQuestion);
            const operator = control('select', 'survey-jump-builder-operator', this.text.jumpBuilderIs);
            // The closed field shows only the sign ("="), the open menu the sign and its words ("=  is").
            JUMP_OPERATORS.forEach(([op, symbol, label]) => {
                const option = new Option(symbol, op);
                option.dataset.short = symbol;
                option.dataset.long = `${symbol}  ${this.text[label]}`;
                operator.add(option);
            });
            operator.title = this.text.jumpBuilderIs;
            const showOperator = which => [...operator.options].forEach(option => {
                option.textContent = option.dataset[which];
            });
            operator.addEventListener('mousedown', () => showOperator('long'));
            operator.addEventListener('keydown', event => {
                if ([' ', 'Enter', 'ArrowDown', 'ArrowUp'].includes(event.key)) showOperator('long');
            });
            ['change', 'blur'].forEach(type => operator.addEventListener(type, () => showOperator('short')));
            const value = control('input', 'survey-jump-builder-value', this.text.jumpBuilderValue);
            value.type = 'text';
            value.placeholder = this.text.jumpBuilderValue;
            const destination = control('select', 'survey-jump-builder-destination', this.text.choose);
            const ok = button(this.text.jumpBuilderOk, () => {
                if (!question.value || !destination.value) {
                    query.textContent = this.text.jumpBuilderMissing;
                    query.classList.add('is-warning');
                    (question.value ? destination : question).focus();
                    return;
                }
                const raw = value.value.trim();
                const literal = /^-?\d+(\.\d+)?$/.test(raw) ? raw : `'${raw.replace(/\\/g, '\\\\').replace(/'/g, "\\'")}'`;
                conditionInput.value = `${question.value} ${operator.value} ${literal}`;
                targetInput.value = destination.value;
                [conditionInput, targetInput].forEach(input => {
                    input.dispatchEvent(new Event('input', {bubbles: true}));
                    input.dispatchEvent(new Event('change', {bubbles: true}));
                });
                this.showJumpQuery(jump);
            });
            ok.className = 'btn btn-link btn-sm survey-jump-builder-ok';
            const query = document.createElement('p');
            query.className = 'survey-jump-query';
            query.setAttribute('aria-live', 'polite');
            builder.append(word(this.text.jumpBuilderIf), question, operator, value,
                word(this.text.jumpBuilderThen), destination, ok, query);
            // Keep the builder's typing out of the survey's own change handling.
            ['input', 'change', 'keydown'].forEach(type => builder.addEventListener(type, event => {
                if (event.target === value && type === 'keydown' && event.key === 'Enter') {
                    event.preventDefault();
                    ok.click();
                }
                event.stopPropagation();
            }));
            details.prepend(builder);
            // Go to question and Delete sit at the end of the If row.
            const actions = details.querySelector(':scope > .page-jump-actions');
            if (actions) query.before(actions);
            conditionInput.addEventListener('input', () => this.showJumpQuery(jump));
            targetInput.addEventListener('change', () => this.showJumpQuery(jump));
            // Start from the jump's current condition when it is a simple comparison.
            const match = decode(conditionInput.value).match(/^\s*([A-Za-z_]\w*)\s*(==|!=|<=|>=|<|>)\s*(.*?)\s*$/);
            builder.dataset.question = match?.[1] || '';
            if (match) {
                operator.value = match[2];
                value.value = match[3].replace(/^(['"])(.*)\1$/, '$2');
            }
            builder.dataset.destination = targetInput.value.trim();
        }
        const question = builder.querySelector('.survey-jump-builder-question');
        const destination = builder.querySelector('.survey-jump-builder-destination');
        // The open menu shows more of each question ("more_chickens - Do you want to see a bonus
        // chicken fact?"); the closed field a short label of about 30 characters, so OK stays on the line.
        const clip = (text, length, finishWord) => {
            if (text.length <= length) return text;
            const cut = text.slice(0, length) + (finishWord ? text.slice(length).match(/^\S*/)?.[0] || '' : '');
            return cut.length < text.length ? cut.replace(/[\s.,;:!?-]+$/, '') + '…' : cut;
        };
        const labels = entry => {
            if (!entry.title) return {long: entry.name, short: entry.name};
            const room = 30 - entry.name.length - 3;
            return {
                long: `${entry.name} - ${clip(entry.title, 60, true)}`,
                short: room >= 4 ? `${entry.name} - ${clip(entry.title, room, false)}` : entry.name
            };
        };
        fillSelect(question, this.text.jumpBuilderQuestion,
            questions.map(entry => [entry.name, labels(entry).short]),
            builder.dataset.question || question.value);
        [...question.options].forEach(option => {
            const entry = questions.find(candidate => candidate.name === option.value);
            if (!entry) return;
            option.dataset.short = labels(entry).short;
            option.dataset.long = labels(entry).long;
        });
        if (!question.dataset.labels) {
            question.dataset.labels = 'true';
            const show = which => [...question.options].forEach(option => {
                if (option.dataset[which]) option.textContent = option.dataset[which];
            });
            question.addEventListener('mousedown', () => show('long'));
            question.addEventListener('keydown', event => {
                if ([' ', 'Enter', 'ArrowDown', 'ArrowUp'].includes(event.key)) show('long');
            });
            ['change', 'blur'].forEach(type => question.addEventListener(type, () => show('short')));
        }
        fillSelect(destination, this.text.choose, destinations, builder.dataset.destination || destination.value);
        delete builder.dataset.question;
        delete builder.dataset.destination;
        this.showJumpQuery(jump, destinationLabel);
    };

    ZSurveyEditorTools.prototype.showJumpQuery = function (jump, destinationLabel) {
        const query = jump.querySelector('.survey-jump-query');
        if (!query) return;
        const decode = document.createElement('textarea');
        decode.innerHTML = jump.querySelector('.jump-condition').value.trim();
        const condition = decode.value;
        const target = jump.querySelector('.jump-target').value.trim();
        query.classList.remove('is-warning');
        query.replaceChildren();
        if (!condition && !target) return;
        const label = document.createElement('span');
        label.className = 'survey-jump-query-label';
        label.textContent = this.text.jumpBuilderQuery;
        const code = document.createElement('code');
        code.textContent = condition || '—';
        const entry = this.entries.find(candidate => candidate.name === target);
        const where = target === 'stop' ? this.text.stop : target === 'submit' ? this.text.submit
            : (destinationLabel ? destinationLabel(target) : entry ? `${this.pageLabel(entry.page)} · ${target}` : target);
        query.append(label, ' ', code, ` → ${where || '…'}`);
    };

    ZSurveyEditorTools.prototype.offerRenameJumps = function (input) {
        const oldName = this.questionNames.get(input);
        const newName = input.value.trim();
        if (['stop', 'submit'].includes(newName)) {
            input.value = oldName && !['stop', 'submit'].includes(oldName) ? oldName : '';
            this.refresh();
            window.z_dialog_alert({
                title: jQuery('<span>').text(this.text.reservedTitle).html(),
                text: jQuery('<span>').text(this.text.reserved).html()
            });
            return;
        }
        this.questionNames.set(input, newName);
        const node = input.closest('.block');
        const entries = () => [...this.pages.querySelectorAll('.question-list > .block')].map(node => ({
            node, name: node.querySelector('input.block-name').value.trim()
        }));
        if (!oldName || oldName === newName || !newName) return;
        const duplicate = entries().some(entry => entry.node !== node && [oldName, newName].includes(entry.name));
        const matchingTargets = targets => duplicate
            // With explicit consent, references to a duplicate can follow this renamed occurrence.
            ? entries().find(entry => entry.name === newName)?.node === node
                ? targets.filter(target => target.value.trim() === oldName) : []
            : renamedJumpTargets(entries(), node, oldName, newName, targets);
        const targets = matchingTargets([...this.pages.querySelectorAll(targetSelector)]);
        const conditions = [...this.pages.querySelectorAll('.jump-condition')].map(target => ({
            target, value: target.value, next: renameCondition(target.value, oldName, newName)
        })).filter(change => change.value !== change.next);
        let updateTargets = !duplicate;
        let updateConditions = !duplicate;
        if (!targets.length && !conditions.length) return;
        const escape = value => jQuery('<span>').text(value).html();
        const references = [
            [targets, this.text.renameJumpsTargets, 'survey-rename-targets'],
            [conditions.map(change => change.target), this.text.renameJumpsConditions, 'survey-rename-conditions']
        ].filter(([fields]) => fields.length > 0);
        const message = `<p><code>${escape(oldName)}</code> → <code>${escape(newName)}</code></p>`
            + `<p>${escape(this.text.renameJumpsText)}</p>`
            + (duplicate ? `<p>${escape(this.text.renameDuplicateReferences)}</p>` : '')
            + '<div class="survey-rename-choices">' + references.map(([fields, label, id]) =>
                `<label><input id="${id}" type="checkbox"${duplicate ? '' : ' checked'}> <span>${escape(label)}: <strong>${fields.length}</strong> — ${escape(referencePages(fields, field => this.pageNumber(field), this.text.pageNr))}</span></label>`).join('') + '</div>';
        window.z_dialog_confirm({
            title: escape(this.text.renameJumpsTitle),
            text: message,
            ok: escape(this.text.renameJumpsUpdate),
            cancel: escape(this.text.renameJumpsKeep),
            on_confirm: () => {
                if (!input.isConnected || input.value.trim() !== newName) return;
                const updated = (updateTargets ? matchingTargets(targets) : [])
                    .filter(target => target.isConnected && this.pages.contains(target))
                    .map(target => ({target, value: target.value, next: newName}));
                if (updateConditions) {
                    updated.push(...conditions.filter(({target, value}) => target.isConnected
                        && this.pages.contains(target) && target.value === value));
                }
                const renamedValue = input.value;
                const notify = field => {
                    field.dispatchEvent(new Event('input', {bubbles: true}));
                    field.dispatchEvent(new Event('change', {bubbles: true}));
                };
                updated.forEach(({target, next}) => {
                    target.value = next;
                    notify(target);
                });
                this.refresh();
                if (updated.length) window.zAdminUndo.show({
                    message: this.text.renameJumpsDone,
                    undone: this.text.renameJumpsUndone,
                    undo: () => {
                        // Restore the operation together; never overwrite a later edit.
                        if (!input.isConnected || !this.pages.contains(input) || input.value !== renamedValue
                            || updated.some(({target, next}) => !target.isConnected
                                || !this.pages.contains(target) || target.value !== next)) return false;
                        input.value = oldName;
                        this.questionNames.set(input, oldName);
                        updated.forEach(({target, value}) => { target.value = value; });
                        notify(input);
                        updated.forEach(({target}) => notify(target));
                        this.refresh();
                        return true;
                    }
                });
            }
        });
        document.getElementById('survey-rename-targets')?.addEventListener('change', event => { updateTargets = event.target.checked; });
        document.getElementById('survey-rename-conditions')?.addEventListener('change', event => { updateConditions = event.target.checked; });
    };

    ZSurveyEditorTools.prototype.renderIncomingJumps = function () {
        const pageNumbers = new Map([...this.pages.children].map((page, index) => [page, index + 1]));
        const source = input => ({
            page: pageNumbers.get(input.closest('.page')),
            node: input.closest('.page-jump, .block')
        });
        const jumps = [...this.pages.querySelectorAll(targetSelector)].map(input => ({
            target: input.value, ...source(input)
        }));
        const incoming = incomingJumps(this.entries, jumps);
        const conditions = incomingConditions([...this.pages.querySelectorAll('.jump-condition')].map(input => ({
            variables: this.cache.get(input.value)?.variables, ...source(input)
        })));
        this.incomingJumps = incoming;
        this.incomingConditionSources = conditions;
        this.referenceRows ||= new WeakMap();
        this.entries.forEach(entry => {
            const heading = entry.node.querySelector('.survey-question-heading');
            if (!heading) return;
            const rows = [
                {kind: 'jumps', label: this.text.jumpsFrom, help: this.text.incomingJumpHelp, sources: incoming.get(entry)},
                {kind: 'conditions', label: this.text.conditionsFrom, help: this.text.incomingConditionHelp, sources: conditions.get(entry.name)}
            ].flatMap(row => [...(row.sources?.values() || [])].sort((a, b) => a.page - b.page)
                .map(source => ({...source, kind: row.kind, label: row.label, help: row.help})));
            const previous = this.referenceRows.get(entry.node);
            // Preserve existing controls and focus when only unrelated fields changed.
            if (previous?.heading === heading && previous.rows.length === rows.length
                && rows.every((row, index) => ['kind', 'page', 'node', 'label', 'help']
                    .every(key => row[key] === previous.rows[index][key]))) return;
            this.referenceRows.set(entry.node, {heading, rows});
            entry.node.querySelectorAll('.survey-incoming-jumps, .survey-incoming-conditions').forEach(row => row.remove());
            // "Jumps from" and "Conditions on" go at the top of the grey options column; a question
            // without that column keeps them on its name's line.
            const options = entry.node.querySelector('.block-options .survey-question-options-section');
            const groups = [];
            let group, kind;
            rows.forEach(row => {
                if (kind !== row.kind) {
                    kind = row.kind;
                    group = document.createElement('div');
                    group.className = `survey-incoming-${kind}`;
                    const label = document.createElement('span');
                    label.textContent = row.label;
                    group.append(label);
                    groups.push(group);
                }
                const control = button(`${this.pageLabel(row.page)}`, () => this.go(row.node));
                control.title = row.help;
                group.append(control);
            });
            if (options) options.prepend(...groups);
            else heading.append(...groups);
        });
    };

    ZSurveyEditorTools.prototype.updateOutlineReferences = function () {
        this.entries.forEach(entry => {
            const control = this.outlineButtons?.get(entry.node);
            const row = control?.parentElement;
            if (!row) return;
            let group = row.querySelector('.survey-outline-references');
            [
                ['incoming', '↪', this.text.jumpsFrom, this.incomingJumps?.get(entry)],
                // Conditions: a fork, as the answer decides which way the survey goes.
                ['condition', 'fa fa-code-fork', this.text.conditionsFrom, this.incomingConditionSources?.get(entry.name)]
            ].forEach(([kind, symbol, label, sources]) => {
                let indicator = group?.querySelector(`.survey-outline-${kind}`);
                const description = sources?.size ? `${label} ${[...sources.keys()]
                    .sort((a, b) => a - b).map(page => `${this.pageLabel(page)}`).join(', ')}` : '';
                if (!description) { indicator?.remove(); return; }
                if (indicator?.title === description) return;
                if (!group) {
                    group = document.createElement('span');
                    group.className = 'survey-outline-references';
                    row.append(group);
                }
                if (!indicator) {
                    const icon = symbol.startsWith('fa ');
                    indicator = button(icon ? '' : symbol, () => this.openReferences(entry.node, kind));
                    if (icon) {
                        const glyph = document.createElement('span');
                        glyph.className = symbol;
                        glyph.setAttribute('aria-hidden', 'true');
                        indicator.append(glyph);
                    }
                    indicator.className = `survey-outline-${kind}`;
                    group.append(indicator);
                }
                indicator.title = description;
                indicator.setAttribute('aria-label', description);
                indicator.setAttribute('aria-haspopup', 'dialog');
            });
            if (group && !group.children.length) group.remove();
        });
    };

    // A question with a warning (such as a duplicate name) gets an alert icon at the right,
    // next to its other icons. The warning itself shows on hover and in the Problems list.
    ZSurveyEditorTools.prototype.updateOutlineWarnings = function () {
        this.entries.forEach(entry => {
            const control = this.outlineButtons?.get(entry.node);
            const row = control?.parentElement;
            if (!row) return;
            const messages = this.questionWarnings?.get(entry.node) || [];
            const description = messages.join(' ');
            let group = row.querySelector('.survey-outline-references');
            let alert = group?.querySelector('.survey-outline-alert');
            control.classList.toggle('has-warning', messages.length > 0);
            if (!messages.length) {
                alert?.remove();
                if (group && !group.children.length) group.remove();
                return;
            }
            if (!group) {
                group = document.createElement('span');
                group.className = 'survey-outline-references';
                row.append(group);
            }
            if (!alert) {
                alert = document.createElement('span');
                alert.className = 'survey-outline-alert';
                alert.setAttribute('role', 'img');
                const icon = document.createElement('span');
                icon.className = 'fa fa-exclamation-triangle';
                icon.setAttribute('aria-hidden', 'true');
                alert.append(icon);
                group.prepend(alert);
            }
            alert.title = description;
            alert.setAttribute('aria-label', description);
        });
    };

    ZSurveyEditorTools.prototype.openReferences = function (node, kind) {
        const name = node.querySelector('input.block-name')?.value || '';
        const isCondition = kind === 'condition';
        const inputs = [...this.pages.querySelectorAll(isCondition ? '.jump-condition' : targetSelector)];
        const first = this.entries.find(entry => entry.name === name);
        const references = inputs.filter(input => isCondition
            ? this.cache.get(input.value)?.variables?.includes(name)
            : first?.node === node && input.value.trim() === name);
        const content = document.createElement('div');
        content.className = 'survey-reference-list';
        references.forEach((input, index) => {
            const jump = input.closest('.page-jump');
            const block = input.closest('.block');
            const label = jump ? this.text.pageJump : block?.querySelector('input.block-name')?.value || this.text.unnamed;
            const control = button('', () => {});
            control.dataset.referenceIndex = index;
            appendQuestionLabel(control, `${this.pageLabel(this.pageNumber(input))} · ${label}`,
                isCondition ? input.value : jump?.querySelector('.jump-condition')?.value || this.text.unconditional);
            content.append(control);
        });
        if (!references.length) content.textContent = this.text.noReferences;
        const dialog = jQuery.dialogAdd({
            title: jQuery('<span>').text(`${isCondition ? this.text.renameJumpsConditions : this.text.renameJumpsTargets}: ${name}`).html(),
            text: content.outerHTML, width: 640, level: 'top'
        });
        if (!dialog) return;
        dialog[0].querySelectorAll('[data-reference-index]').forEach(control => {
            control.addEventListener('click', () => {
                const input = references[Number(control.dataset.referenceIndex)];
                dialog.modal('hide');
                this.go(input);
            });
        });
    };

    // "Page 3": one translatable text with the number in it.
    ZSurveyEditorTools.prototype.pageLabel = function (n) {
        return (this.text.pageNr || 'Page {n}').replace('{n}', n);
    };

    ZSurveyEditorTools.prototype.caption = function (entry) {
        return `${this.pageLabel(entry.page)} · ${entry.name || this.text.unnamed}${entry.title ? ' · ' + entry.title : ''}`;
    };

    // Text editors above can load while the page scrolls to a question, and push it away. Once the
    // page stands still, put the question in its place, unless the user does something first.
    ZSurveyEditorTools.prototype.landOn = function (block, distance) {
        this.stopLanding?.();
        const container = this.scrollContainer === window ? document.documentElement : this.scrollContainer;
        const events = ['wheel', 'touchstart', 'pointerdown', 'keydown'];
        let last;
        let still = 0;
        let checks = 0;
        const timer = setInterval(() => {
            if (!block.isConnected || ++checks > 40) return stop();
            const position = container.scrollTop;
            still = position === last ? still + 1 : 0;
            last = position;
            if (still < 2) return;
            const off = distance();
            const atEnd = off > 0 && container.scrollTop + container.clientHeight >= container.scrollHeight - 2;
            if (Math.abs(off) > 2 && !atEnd) this.scrollContainer.scrollBy({top: off, behavior: 'instant'});
            else if (still > 8) stop();
        }, 100);
        const stop = () => {
            clearInterval(timer);
            events.forEach(type => window.removeEventListener(type, stop, true));
            this.stopLanding = undefined;
        };
        events.forEach(type => window.addEventListener(type, stop, {capture: true, passive: true}));
        this.stopLanding = stop;
    };

    ZSurveyEditorTools.prototype.go = function (node, takeFocus = true) {
        if (!node?.isConnected) return;
        const block = node.closest('.block, .page-jump') || node;
        this.markCurrent(block);
        this.setQuestionPageExpanded(block.closest('.page'), true);
        this.resizeColumns();
        const distance = () => block.getBoundingClientRect().top
            - (block.matches('.page') ? this.viewable.top : this.questionViewportTop(block)) - 16;
        this.scrollContainer.scrollBy({
            top: distance(),
            behavior: window.matchMedia('(prefers-reduced-motion: reduce)').matches ? 'instant' : 'smooth'
        });
        this.landOn?.(block, distance);
        if (block.matches('.block, .page-jump')) this.pickQuestion(block);
        else {
            this.pickedNode = this.revealedPick = undefined;
            this.selectOutline(block);
        }
        // Jumping to a page's options area gives it a short yellow highlight.
        const area = block.matches('.survey-page-options') && (block.closest('.jumps') || block);
        if (area) {
            area.classList.remove('survey-flash');
            void area.offsetWidth; // restart the highlight
            area.classList.add('survey-flash');
            const done = event => {
                if (event.animationName !== 'survey-problems-flash') return;
                area.classList.remove('survey-flash');
                area.removeEventListener('animationend', done);
            };
            area.addEventListener('animationend', done);
        }
        if (!takeFocus) return;
        const focus = node.matches('input, textarea, button') ? node : node.querySelector('input.block-name, input');
        focus?.focus({preventScroll: true});
    };

    // Show a question by its name, with a short yellow highlight: from the pen in the side panel,
    // or from ?edit_block=name in the address.
    ZSurveyEditorTools.prototype.goToBlockName = function (name) {
        const block = [...this.pages.querySelectorAll('li.block')]
            .find(li => li.querySelector('input.block-name')?.value === name);
        if (!block) return false;
        const tab = document.querySelector('a[data-tab-hash="questions"]');
        if (tab && !tab.parentElement.classList.contains('active')) window.jQuery?.(tab).tab('show');
        setTimeout(() => {
            this.go(block);
            block.classList.remove('survey-block-arrive');
            void block.offsetWidth;
            block.classList.add('survey-block-arrive');
            const done = event => {
                if (event.target !== block || event.animationName !== 'survey-block-arrive-flash') return;
                block.classList.remove('survey-block-arrive');
                block.removeEventListener('animationend', done);
            };
            block.addEventListener('animationend', done);
        }, tab ? 50 : 0);
        return true;
    };

    // A click on a question in the side panel: show it in the outline and the editor. The focus stays
    // in the side panel, and another tab than Questions stays open.
    ZSurveyEditorTools.prototype.followBlockName = function (name) {
        const block = [...this.pages.querySelectorAll('li.block')]
            .find(li => li.querySelector('input.block-name')?.value === name);
        if (!block || block === this.currentNode || !this.root.offsetParent) return;
        this.go(block, false);
    };

    // A small popover next to the jump's arrow, for jumps to Stop or Submit that have no place to go.
    // A click anywhere else, or Escape, only closes it.
    ZSurveyEditorTools.prototype.jumpNotice = function (anchor, message) {
        this.closeJumpNotice?.();
        const pop = document.createElement('div');
        pop.className = 'survey-jump-notice';
        pop.setAttribute('role', 'status');
        pop.textContent = message;
        document.body.append(pop);
        const box = anchor.getBoundingClientRect();
        const width = pop.offsetWidth;
        pop.style.top = `${box.bottom + 8}px`;
        pop.style.left = `${Math.max(8, Math.min(box.left + box.width / 2 - width / 2, window.innerWidth - width - 8))}px`;
        pop.style.setProperty('--arrow-left', `${box.left + box.width / 2 - parseFloat(pop.style.left)}px`);
        const outside = event => {
            if (pop.contains(event.target)) return;
            event.preventDefault();
            event.stopPropagation();
            // The click that follows this press must not open or follow anything.
            document.addEventListener('click', swallowClick, {capture: true, once: true});
            close();
        };
        const swallowClick = event => { event.preventDefault(); event.stopPropagation(); };
        const key = event => { if (event.key === 'Escape') close(); };
        const close = () => {
            pop.remove();
            document.removeEventListener('pointerdown', outside, true);
            document.removeEventListener('keydown', key, true);
            window.removeEventListener('scroll', close, true);
            this.closeJumpNotice = null;
        };
        // Wait for the opening click to finish before listening for outside clicks.
        setTimeout(() => {
            if (!pop.isConnected) return;
            document.addEventListener('pointerdown', outside, true);
            document.addEventListener('keydown', key, true);
            window.addEventListener('scroll', close, true);
        });
        this.closeJumpNotice = close;
    };

    ZSurveyEditorTools.prototype.goTarget = function (input) {
        const entry = this.entries.find(candidate => candidate.name === input.value.trim());
        const value = input.value.trim();
        if (value === 'stop' || value === 'submit') {
            this.jumpNotice(input.closest('.page-jump')?.querySelector('.survey-jump-go') || input,
                value === 'stop' ? this.text.jumpStop : this.text.jumpSubmit);
            return;
        }
        if (!entry) return;
        this.go(entry.node);
        // The jump's destination page gets a short yellow highlight.
        const page = entry.node.closest('.page');
        if (page) {
            page.classList.remove('survey-page-flash');
            void page.offsetWidth; // restart the highlight
            page.classList.add('survey-page-flash');
            // Only its own end counts: other animations inside the page bubble up too.
            const done = event => {
                if (event.animationName !== 'survey-page-flash') return;
                page.classList.remove('survey-page-flash');
                page.removeEventListener('animationend', done);
            };
            page.addEventListener('animationend', done);
        }
    };

    ZSurveyEditorTools.prototype.renderOutline = function () {
        if (this.outlineDragging) return;
        const nav = this.tools.querySelector('.survey-outline');
        const scrollTop = nav.scrollTop;
        const list = document.createElement('ul');
        const query = this.outlineSearch.value;
        this.outlineButtons = new Map();
        let matched = 0;
        [...this.pages.children].forEach((page, index) => {
            const entries = this.entries.filter(entry => entry.node.closest('.page') === page && matches(entry, query));
            if (query && !entries.length && !String(index + 1).includes(query.trim())) return;
            const item = document.createElement('li');
            item.className = 'survey-outline-page';
            jQuery(item).data('survey-node', page);
            // No caret: clicking a collapsed page opens it; Expand all / Collapse all do the rest.
            // Clicking an open page closes it, here and in the main frame, and the button stays
            // under the mouse. Clicking a closed page opens it and goes there.
            const pageButton = button('', () => {
                if (!query.trim() && !this.collapsedPages.has(page)) {
                    const before = pageButton.getBoundingClientRect().top;
                    const mainHeader = page.querySelector(':scope > .survey-page-header');
                    const headerTop = mainHeader?.getBoundingClientRect().top;
                    this.setPageExpanded(page, false);
                    this.closedPages.add(page);
                    this.setQuestionPageExpanded(page, false);
                    this.resizeColumns();
                    const shift = mainHeader ? mainHeader.getBoundingClientRect().top - headerTop : 0;
                    if (Math.abs(shift) > 1) this.scrollContainer.scrollBy({top: shift, behavior: 'instant'});
                    nav.scrollTop += pageButton.getBoundingClientRect().top - before;
                    return;
                }
                this.closedPages.delete(page);
                if (this.collapsedPages.has(page)) this.setPageExpanded(page, true);
                this.go(page);
            });
            pageButton.className = 'survey-outline-page-button';
            // No separate number box: the label itself turns into a blue block when selected.
            const label = document.createElement('span');
            label.className = 'survey-outline-page-label';
            label.textContent = `${this.pageLabel(index + 1)}`;
            const count = document.createElement('span');
            count.className = 'survey-outline-page-count';
            count.textContent = entries.length;
            pageButton.append(label, count);
            this.outlineButtons.set(page, pageButton);
            const header = document.createElement('div');
            header.className = 'survey-outline-page-header';
            header.append(pageButton);
            item.append(header);
            const questions = document.createElement('ul');
            questions.className = 'survey-outline-questions';
            questions.id = 'survey-outline-questions-' + page.id;
            pageButton.setAttribute('aria-controls', questions.id);
            const expanded = !!query.trim() || !this.collapsedPages.has(page);
            this.updatePageDisclosure(pageButton, questions, expanded, index + 1);
            jQuery(questions).data('survey-node', page.querySelector('.question-list'));
            if (!page.querySelector('.question-list > li')) {
                const empty = document.createElement('li');
                empty.className = 'survey-outline-empty';
                empty.textContent = this.text.noQuestions;
                questions.append(empty);
            }
            entries.forEach(entry => {
                const question = document.createElement('li');
                question.className = 'survey-outline-question-row';
                jQuery(question).data('survey-node', entry.node);
                const control = button('', () => this.go(entry.node));
                control.className = 'survey-outline-question';
                control.title = `${entry.name || this.text.unnamed}${entry.title ? ' · ' + entry.title : ''}`;
                const name = document.createElement('span');
                name.className = 'survey-outline-name';
                name.textContent = entry.name || this.text.unnamed;
                if (entry.node.querySelector('input[name="blocks[].is_disabled"]:checked')) {
                    control.classList.add('is-disabled');
                    const disabled = document.createElement('span');
                    disabled.className = 'survey-disabled-label';
                    disabled.textContent = this.text.disabled;
                    name.append(disabled);
                    control.title += ` · ${this.text.disabled}`;
                }
                const title = document.createElement('span');
                title.className = 'survey-outline-title';
                title.textContent = entry.title;
                control.append(name, title);
                this.outlineButtons.set(entry.node, control);
                question.append(control);
                questions.append(question);
                matched++;
            });
            item.append(questions);
            const optionsRow = this.outlinePageOptions(page);
            if (optionsRow && !query.trim()) item.append(optionsRow);
            list.append(item);
        });
        // Release sortable handlers before replacing the generated outline.
        jQuery(nav).find('.ui-sortable').sortable('destroy');
        nav.replaceChildren(list);
        this.updateOutlineReferences();
        this.updateOutlineWarnings();
        if (!query.trim()) this.enableOutlineSorting(list);
        if (!list.children.length) {
            const empty = document.createElement('p');
            empty.className = 'survey-outline-empty';
            empty.textContent = this.pages.children.length ? this.text.empty : this.text.noPages;
            nav.replaceChildren(empty);
        }
        nav.scrollTop = scrollTop;
        this.tools.querySelectorAll('.survey-outline-controls button').forEach(control => {
            control.disabled = !!query.trim();
        });
        this.tools.querySelector('.survey-outline-count').textContent = `${matched} / ${this.entries.length}`;
        this.selectOutline(this.currentNode?.isConnected ? this.currentNode : this.entries[0]?.node);
    };

    // Under a page's questions: an options icon, plus the page options and jumps that are set,
    // in small text. Clicking it goes to the page options in the main frame.
    ZSurveyEditorTools.prototype.outlinePageOptions = function (page) {
        const options = page.querySelector('.survey-page-options');
        if (!options) return null;
        const lines = [];
        if (options.querySelector('input[name="page-options-is_stop_page"]')?.checked) lines.push(this.text.pageNoNext);
        if (options.querySelector('input[name="page-options-is_no_back"]')?.checked) lines.push(this.text.pageNoBack);
        const destination = target => {
            if (target === 'stop') return this.text.stop;
            if (target === 'submit') return this.text.submit;
            const entry = this.entries.find(candidate => candidate.name === target);
            return entry ? `${this.pageLabel(entry.page)} · ${target}` : target || '…';
        };
        page.querySelectorAll('.jump-list .page-jump').forEach(jump => {
            // Stored conditions can contain HTML entities (&#39;); show them as typed.
            const decode = document.createElement('textarea');
            decode.innerHTML = jump.querySelector('.jump-condition')?.value.trim() || '';
            // Readable: "if more_chickens = 0" instead of "more_chickens == '0'".
            const condition = decode.value
                .replace(/\s*(==|!=|<=|>=)\s*/g, (match, op) => ` ${({'==': '=', '!=': '≠', '<=': '≤', '>=': '≥'})[op]} `)
                .replace(/(['"])(.*?)\1/g, '$2');
            const target = jump.querySelector('.jump-target')?.value.trim();
            if (condition || target) lines.push(`${condition ? this.text.pageJumpIf + ' ' + condition + ' ' : ''}→ ${destination(target)}`);
        });
        const control = button('', () => this.go(options));
        control.className = 'survey-outline-options';
        control.title = this.text.pageOptions;
        control.setAttribute('aria-label', [this.text.pageOptions, ...lines].join(' · '));
        // A thin-line gear (Font Awesome 4 in the admin has no light icons).
        const icon = document.createElement('span');
        icon.className = 'survey-outline-options-icon';
        icon.setAttribute('aria-hidden', 'true');
        icon.innerHTML = '<svg viewBox="0 0 24 24" width="18" height="18" fill="none" stroke="currentColor" stroke-width="1.2" stroke-linejoin="round">'
            + '<path d="M19.44 10.02 L21.86 10.31 L21.86 13.69 L19.44 13.98 L18.66 15.86 L20.17 17.77 L17.77 20.17 L15.86 18.66 L13.98 19.44 L13.69 21.86 L10.31 21.86 L10.02 19.44 L8.14 18.66 L6.23 20.17 L3.83 17.77 L5.34 15.86 L4.56 13.98 L2.14 13.69 L2.14 10.31 L4.56 10.02 L5.34 8.14 L3.83 6.23 L6.23 3.83 L8.14 5.34 L10.02 4.56 L10.31 2.14 L13.69 2.14 L13.98 4.56 L15.86 5.34 L17.77 3.83 L20.17 6.23 L18.66 8.14 Z"/>'
            + '<circle cx="12" cy="12" r="3.4"/></svg>';
        control.append(icon);
        if (lines.length) {
            const list = document.createElement('span');
            list.className = 'survey-outline-options-lines';
            lines.forEach(line => {
                const text = document.createElement('span');
                text.textContent = line;
                list.append(text);
            });
            control.append(list);
        }
        return control;
    };

    ZSurveyEditorTools.prototype.updatePageDisclosure = function (toggle, questions, expanded, number) {
        // The page button itself carries the expanded state (there is no caret any more).
        questions.hidden = !expanded;
        toggle?.setAttribute('aria-expanded', String(expanded));
    };

    // Remember page nodes rather than page numbers, so reordering keeps their state.
    ZSurveyEditorTools.prototype.setPageExpanded = function (page, expanded, manual = true) {
        // Explicit disclosure controls (including Expand all) override scroll following.
        if (manual) {
            if (expanded) this.manuallyExpandedPages.add(page);
            else this.manuallyExpandedPages.delete(page);
        }
        if (expanded) this.collapsedPages.delete(page);
        else this.collapsedPages.add(page);
        const header = this.outlineButtons.get(page)?.parentElement;
        if (!header) return;
        this.updatePageDisclosure(header.querySelector('.survey-outline-page-button'),
            header.nextElementSibling, expanded, this.pageNumber(page));
    };

    ZSurveyEditorTools.prototype.setAllPagesExpanded = function (expanded) {
        [...this.pages.children].forEach(page => this.setPageExpanded(page, expanded));
    };

    ZSurveyEditorTools.prototype.redirectChoicesHtml = function (id, choices) {
        const escape = value => jQuery('<span>').text(value).html();
        // IDs are fixed internal strings; option values are numeric indexes.
        return `<fieldset id="${id}" class="survey-redirect-choices"><legend>${escape(this.text.deleteRedirect)}</legend>`
            + choices.map((choice, index) => {
                const caption = choice.title ? `<span class="survey-redirect-question-text">${escape(choice.title)}</span>` : '';
                return `<label><input type="radio" name="${id}" value="${index}"${index === 0 ? ' checked' : ''}><span><span class="survey-redirect-summary">${escape(choice.label)}</span>${caption}</span></label>`;
            }).join('')
            + '</fieldset>';
    };

    ZSurveyEditorTools.prototype.setupDeletionReplacement = function (id, node, targets, conditions, names) {
        const fieldset = document.getElementById(id);
        const state = {changes: () => []};
        if (!fieldset) return state;
        const radios = fieldset.querySelectorAll('input[type="radio"]');
        const custom = radios[radios.length - 1];
        custom.classList.add('survey-replacement-radio');
        const group = document.createElement('div');
        group.className = 'survey-delete-replacement';
        const input = document.createElement('input');
        input.type = 'text';
        input.className = 'form-control';
        input.setAttribute('aria-label', this.text.chooseReplacement);
        input.setAttribute('autocomplete', 'off');
        input.setAttribute('data-1p-ignore', 'true');
        group.append(input);
        const update = document.createElement('input');
        update.type = 'checkbox';
        update.checked = true;
        if (conditions.length) {
            const label = document.createElement('label');
            label.append(update, document.createTextNode(this.text.deleteUpdateConditions));
            group.append(label);
        }
        fieldset.append(group);
        input.surveyDestinationFilter = entry => !node.contains(entry.node) && !entry.disabled
            && this.entries.filter(candidate => candidate.name === entry.name).length === 1;
        this.enhanceTarget(input);
        input.addEventListener('change', () => {
            custom.checked = true;
            custom.dispatchEvent(new Event('change', {bubbles: true}));
        });
        const snapshots = [...targets, ...conditions].map(target => ({target, value: target.value}));
        state.changes = () => {
            if (!custom.checked) return [];
            const blocks = [...this.pages.querySelectorAll('.question-list > .block')];
            const nameOf = block => block.querySelector('input.block-name')?.value.trim();
            const candidates = blocks.filter(block => nameOf(block) === input.value);
            const replacement = candidates[0];
            if (!input.value || ['stop', 'submit'].includes(input.value) || candidates.length !== 1
                || node.contains(replacement) || replacement.querySelector('input[name="blocks[].is_disabled"]:checked')) {
                window.z_dialog_alert({text: jQuery('<span>').text(this.text.deleteChooseValidReplacement).html()});
                return null;
            }
            const oldNames = names.filter(name => node.contains(blocks.find(block => nameOf(block) === name)));
            const unresolved = [];
            const changes = snapshots.filter(({target, value}) => this.pages.contains(target)
                && !node.contains(target) && target.value === value).flatMap(change => {
                let next = change.value;
                if (targets.includes(change.target)) {
                    if (oldNames.includes(change.value.trim())) next = input.value;
                } else if (update.checked) {
                    const parsed = this.cache.get(change.value);
                    const referenced = names.filter(name => parsed?.variables?.includes(name));
                    if (parsed?.status !== 'ok' || referenced.some(name => !oldNames.includes(name)
                        || renameCondition(change.value, name, input.value) === change.value)) {
                        unresolved.push(change);
                    } else {
                        next = referenced.reduce((expression, name) =>
                            renameCondition(expression, name, input.value), change.value);
                    }
                }
                return next === change.value ? [] : [{...change, next}];
            });
            if (unresolved.length) {
                const escape = value => jQuery('<span>').text(value).html();
                window.z_dialog_alert({text: `<p>${escape(this.text.deleteUnrewritableConditions)}</p><ul>`
                    + unresolved.map(({target, value}) => `<li>${escape(this.pageLabel(this.pageNumber(target)))}: <code>${escape(value)}</code></li>`).join('') + '</ul>'});
                return null;
            }
            return changes;
        };
        return state;
    };

    ZSurveyEditorTools.prototype.deletionReferenceSummary = function (targets, conditions) {
        const escape = value => jQuery('<span>').text(value).html();
        return '<ul>' + [
            [targets, this.text.renameJumpsTargets],
            [conditions, this.text.renameJumpsConditions]
        ].filter(([fields]) => fields.length).map(([fields, label]) => {
            const pages = referencePages(fields, field => this.pageNumber(field), this.text.pageNr);
            return `<li>${escape(label)}: <strong>${fields.length}</strong> — ${escape(pages)}</li>`;
        }).join('') + '</ul>';
    };

    ZSurveyEditorTools.prototype.offerDeleteQuestion = function (node, afterChange) {
        this.refresh();
        const entry = this.entries.find(entry => entry.node === node);
        if (!entry?.name) return false;
        const targets = this.entries.find(candidate => candidate.name === entry.name) === entry
            ? [...this.pages.querySelectorAll(targetSelector)].filter(input =>
                !node.contains(input) && input.value.trim() === entry.name) : [];
        const conditions = deletionConditions([...this.pages.querySelectorAll('.jump-condition')],
            node, [entry.name], this.cache);
        if (!targets.length && !conditions.length) return false;
        const escape = value => jQuery('<span>').text(value).html();
        const pickerId = 'survey-delete-reference-target';
        const choices = [{value: '', label: this.text.deleteKeepTargets}];
        const enabledNeighbour = direction => {
            for (let neighbour = node[direction]; neighbour; neighbour = neighbour[direction]) {
                if (neighbour.parentElement !== node.parentElement) break;
                if (this.entries.some(entry => entry.node === neighbour)
                    && !neighbour.querySelector('input[name="blocks[].is_disabled"]:checked')) return neighbour;
            }
        };
        const neighbours = [
            [enabledNeighbour('nextElementSibling'), this.text.deleteNext],
            [enabledNeighbour('previousElementSibling'), this.text.deletePrevious]
        ];
        neighbours.forEach(([neighbour, direction]) => {
            const candidate = this.entries.find(entry => entry.node === neighbour);
            // Only offer destinations that resolve to this exact neighbouring question.
            if (candidate?.name && !['stop', 'submit'].includes(candidate.name)
                && this.entries.find(entry => entry.name === candidate.name) === candidate) {
                choices.push({value: candidate.name, label: `${direction}: ${this.caption({...candidate, title: ''})}`, title: candidate.title});
            }
        });
        choices.push({value: '', label: this.text.chooseReplacement});
        let replacement;
        let destination = '';
        let message = `<div class="survey-delete-question"><strong>${escape(entry.name)}</strong>`
            + (entry.title ? `<span>${escape(entry.title)}</span>` : '') + '</div>'
            + `<p>${escape(this.text.deleteReferences)}</p>`
            + this.deletionReferenceSummary(targets, conditions);
        if (conditions.length) message += `<p>${escape(this.text.deleteConditions)}</p>`;
        if (conditions.some(input => this.cache.get(input.value)?.status !== 'ok')) message += `<p>${escape(this.text.deleteUncheckedConditions)}</p>`;
        if (choices.length > 1) {
            message += this.redirectChoicesHtml(pickerId, choices);
        }
        window.z_dialog_confirm({
            title: escape(this.text.deleteReferencedTitle), text: message,
            ok: escape(this.text.deleteQuestion), cancel: escape(this.text.deleteCancel),
            on_confirm: () => {
                if (!this.pages.contains(node) || node.querySelector('input.block-name')?.value.trim() !== entry.name) return;
                const candidate = neighbours.map(([node]) => node).find(neighbour =>
                    neighbour && [enabledNeighbour('nextElementSibling'), enabledNeighbour('previousElementSibling')].includes(neighbour)
                    && neighbour.querySelector('input.block-name')?.value.trim() === destination);
                const first = [...this.pages.querySelectorAll('.question-list > .block')].find(block =>
                    block.querySelector('input.block-name')?.value.trim() === destination);
                const original = [...this.pages.querySelectorAll('.question-list > .block')].find(block =>
                    block.querySelector('input.block-name')?.value.trim() === entry.name);
                const changes = destination && candidate && candidate === first && original === node ? targets.filter(target =>
                    this.pages.contains(target) && target.value.trim() === entry.name)
                    .map(target => ({target, value: target.value, next: destination})) : [];
                const replacements = replacement?.changes();
                if (replacements === null) return;
                changes.push(...(replacements || []));
                changes.forEach(({target, next}) => { target.value = next; });
                this.deleteItem(node, afterChange, changes);
            }
        });
        document.getElementById(pickerId)?.addEventListener('change', event => {
            destination = choices[Number(event.target.value)]?.value || '';
        });
        replacement = this.setupDeletionReplacement(pickerId, node, targets, conditions, [entry.name]);
        return true;
    };

    ZSurveyEditorTools.prototype.offerDeletePage = function (node, afterChange) {
        this.refresh();
        const names = new Set(this.entries.filter(entry => node.contains(entry.node))
            .map(entry => entry.name).filter(Boolean));
        if (!names.size) return false;
        // References on the deleted page disappear with it and need no warning.
        const targets = [...this.pages.querySelectorAll(targetSelector)].filter(input => {
            const name = input.value.trim();
            if (node.contains(input) || ['stop', 'submit'].includes(name)) return false;
            const destination = this.entries.find(entry => entry.name === name);
            return destination && node.contains(destination.node);
        });
        const conditions = deletionConditions([...this.pages.querySelectorAll('.jump-condition')],
            node, [...names], this.cache);
        if (!targets.length && !conditions.length) return false;
        const escape = value => jQuery('<span>').text(value).html();
        const firstEnabled = page => page && [...page.querySelectorAll('.question-list > .block')]
            .find(question => !question.querySelector('input[name="blocks[].is_disabled"]:checked'));
        const enabledPage = direction => {
            for (let page = node[direction]; page; page = page[direction]) {
                if (firstEnabled(page)) return page;
            }
        };
        const neighbours = [
            ['nextElementSibling', this.text.deleteNextPage],
            ['previousElementSibling', this.text.deletePreviousPage]
        ].flatMap(([direction, label]) => {
            const page = enabledPage(direction);
            const question = firstEnabled(page);
            const entry = this.entries.find(entry => entry.node === question);
            return entry?.name && !['stop', 'submit'].includes(entry.name)
                && this.entries.find(candidate => candidate.name === entry.name) === entry
                ? [{page, question, name: entry.name, caption: this.caption({...entry, title: ''}), title: entry.title, label, direction}] : [];
        });
        const snapshots = targets.map(target => ({target, value: target.value}));
        let selected;
        let replacement;
        const pickerId = 'survey-delete-page-reference-target';
        const choices = [{label: this.text.deleteKeepTargets}, ...neighbours.map(entry => ({
            label: `${entry.label}: ${entry.caption}`, title: entry.title
        })), {label: this.text.chooseReplacement}];
        let message = `<p>${escape(this.text.deletePageReferences)}</p>`
            + this.deletionReferenceSummary(targets, conditions)
            + `<p>${escape(this.text.deletePageReview)}</p>`;
        if (conditions.some(input => this.cache.get(input.value)?.status !== 'ok')) message += `<p>${escape(this.text.deleteUncheckedConditions)}</p>`;
        message += this.redirectChoicesHtml(pickerId, choices);
        window.z_dialog_confirm({
            title: escape(this.text.deleteReferencedPageTitle), text: message,
            ok: escape(this.text.deletePage), cancel: escape(this.text.deleteCancel),
            on_confirm: () => {
                if (!this.pages.contains(node)) return;
                const blocks = [...this.pages.querySelectorAll('.question-list > .block')];
                const first = name => blocks.find(block => block.querySelector('input.block-name')?.value.trim() === name);
                const valid = selected && enabledPage(selected.direction) === selected.page
                    && firstEnabled(selected.page) === selected.question
                    && first(selected.name) === selected.question;
                const changes = valid ? snapshots.filter(({target, value}) => this.pages.contains(target)
                    && !node.contains(target) && target.value === value && node.contains(first(value.trim())))
                    .map(change => ({...change, next: selected.name})) : [];
                const replacements = replacement?.changes();
                if (replacements === null) return;
                changes.push(...(replacements || []));
                changes.forEach(({target, next}) => { target.value = next; });
                this.deleteItem(node, afterChange, changes);
            }
        });
        document.getElementById(pickerId)?.addEventListener('change', event => {
            selected = neighbours[Number(event.target.value) - 1];
        });
        replacement = this.setupDeletionReplacement(pickerId, node, targets, conditions, [...names]);
        return true;
    };

    ZSurveyEditorTools.prototype.deleteItem = function (node, afterChange, referenceChanges) {
        if (!this.pages.contains(node)) return;
        if (referenceChanges === undefined && node.matches('.block') && this.offerDeleteQuestion(node, afterChange)) return;
        if (referenceChanges === undefined && node.matches('.page') && this.offerDeletePage(node, afterChange)) return;
        const change = {node, parent: node.parentElement, next: node.nextElementSibling,
            previous: node.previousElementSibling, deleted: true, afterChange, referenceChanges};
        const content = jQuery(node);
        z_editor_save(content);
        z_editor_remove(content);
        content.detach();
        node.style.display = '';
        afterChange?.();
        jQuery(this.root.closest('form')).trigger('z:editorChange');
        this.schedule();
        this.offerMoveUndo(change);
    };

    // Editors retain the nodes; the shared admin banner owns timing and dismissal.
    ZSurveyEditorTools.prototype.offerMoveUndo = function (move) {
        window.zAdminUndo.show({
            message: move.deleted
                ? this.text[move.node.matches('.page') ? 'pageDeleted'
                    : move.node.matches('.page-jump') ? 'jumpDeleted'
                    : move.node.matches('.survey-answer-option') ? 'answerDeleted' : 'questionDeleted'] : this.text.moved,
            undone: move.deleted ? this.text.restored : this.text.undone,
            undo: () => this.undoMove(move),
            discard: () => { if (move.deleted) jQuery(move.node).remove(); }
        });
    };

    ZSurveyEditorTools.prototype.offerAddUndo = function (node) {
        if (!this.pages.contains(node)) return;
        window.zAdminUndo.show({
            message: this.text.questionAdded,
            undone: this.text.addUndone,
            undo: () => {
                if (!this.pages.contains(node)) return false;
                const content = jQuery(node);
                z_editor_remove(content);
                content.remove();
                jQuery(this.root.closest('form')).trigger('z:editorChange');
                this.schedule();
                return true;
            }
        });
    };

    ZSurveyEditorTools.prototype.undoMove = function (move) {
        if (!move || (!move.deleted && !this.pages.contains(move.node)) || !this.pages.contains(move.parent)) return false;
        if (move.referenceChanges?.some(({target, next}) => !this.pages.contains(target) || target.value !== next)) return false;
        const content = jQuery(move.node);
        if (!move.deleted) {
            z_editor_save(content);
            z_editor_remove(content);
        }
        const next = move.next?.parentElement === move.parent ? move.next
            : move.previous?.parentElement === move.parent ? move.previous.nextElementSibling : null;
        move.parent.insertBefore(move.node, next);
        z_editor_add(content);
        move.referenceChanges?.forEach(({target, value}) => { target.value = value; });
        move.afterChange?.();
        jQuery(this.root.closest('form')).trigger('z:editorChange');
        this.schedule();
        return true;
    };

    // Sort lightweight outline rows, then move the original form nodes once on drop.
    // Saving/removing/readding rich-text editors preserves unsaved translated content.
    ZSurveyEditorTools.prototype.enableOutlineSorting = function (list) {
        let hoverPage;
        let hoverTimer;
        let scrollFrame;
        let pointer;
        let lastFrame;
        const nav = list.parentElement;
        const trackPointer = event => {
            pointer = {x: event.pageX - window.scrollX, y: event.pageY - window.scrollY};
        };
        const scrollOutline = time => {
            if (!this.outlineDragging || !nav.isConnected) return;
            const elapsed = lastFrame === undefined ? 0 : Math.min(time - lastFrame, 50);
            lastFrame = time;
            if (pointer) {
                const speed = outlineScrollSpeed(nav.getBoundingClientRect(), pointer.x, pointer.y);
                const previous = nav.scrollTop;
                nav.scrollTop += speed * elapsed / 1000;
                if (nav.scrollTop !== previous) {
                    jQuery(list).sortable('refreshPositions');
                    jQuery(list).find('.survey-outline-questions').sortable('refreshPositions');
                    // Reposition the helper and drop placeholder even without pointer movement.
                    jQuery(document).trigger(jQuery.Event('mousemove', {
                        pageX: pointer.x + window.scrollX,
                        pageY: pointer.y + window.scrollY,
                        which: 1
                    }));
                }
            }
            scrollFrame = requestAnimationFrame(scrollOutline);
        };
        const stopScrolling = () => {
            cancelAnimationFrame(scrollFrame);
            pointer = null;
            lastFrame = undefined;
        };
        const clearHover = () => {
            clearTimeout(hoverTimer);
            hoverPage = null;
        };
        const expandHoveredPage = event => {
            const nav = list.parentElement.getBoundingClientRect();
            const x = event.pageX - window.scrollX;
            const y = event.pageY - window.scrollY;
            // Hit-test headers directly: the dragged helper covers the pointer target.
            const item = x >= nav.left && x <= nav.right && y >= nav.top && y <= nav.bottom
                ? [...list.children].find(row => {
                    const header = row.querySelector('.survey-outline-page-header');
                    const rect = header.getBoundingClientRect();
                    return y >= rect.top && y <= rect.bottom;
                }) : null;
            const page = item && jQuery(item).data('survey-node');
            const collapsed = page && this.collapsedPages.has(page) ? page : null;
            if (collapsed === hoverPage) return;
            clearHover();
            if (!collapsed) return;
            hoverPage = collapsed;
            // A short dwell avoids expanding every page while passing through it.
            hoverTimer = setTimeout(() => {
                this.setPageExpanded(collapsed, true, false);
                jQuery(list).find('.survey-outline-questions').sortable('refresh');
                clearHover();
            }, 350);
        };
        const stop = (event, ui) => {
            stopScrolling();
            clearHover();
            const node = ui.item.data('survey-node');
            const next = ui.item.next().data('survey-node');
            const parent = ui.item.parent().data('survey-node');
            if (node && parent && (node.parentElement !== parent || node.nextElementSibling !== (next || null))) {
                const move = {node, parent: node.parentElement, next: node.nextElementSibling, previous: node.previousElementSibling};
                const content = jQuery(node);
                z_editor_save(content);
                z_editor_remove(content);
                parent.insertBefore(node, next || null);
                z_editor_add(content);
                jQuery(this.root.closest('form')).trigger('z:editorChange');
                this.offerMoveUndo(move);
            }
            this.outlineDragging = false;
            // Let sortable finish cleaning up before rebuilding its DOM.
            this.schedule();
        };
        const options = {
            axis: 'y',
            distance: 6,
            cancel: 'input, textarea, select, option',
            tolerance: 'pointer',
            placeholder: 'survey-outline-placeholder',
            forcePlaceholderSize: true,
            // Own the overview scroll loop instead of scrolling the document.
            scroll: false,
            start: event => {
                this.outlineDragging = true;
                trackPointer(event);
                lastFrame = undefined;
                scrollFrame = requestAnimationFrame(scrollOutline);
            },
            sort: trackPointer,
            deactivate: () => { stopScrolling(); clearHover(); },
            stop
        };
        jQuery(list).data('survey-node', this.pages).sortable({
            ...options,
            items: '> .survey-outline-page',
            handle: '.survey-outline-page-button'
        });
        jQuery(list).find('.survey-outline-questions').sortable({
            ...options,
            items: '> li:not(.survey-outline-empty)',
            handle: '.survey-outline-question',
            connectWith: '#admin-survey-questions .survey-outline-questions',
            sort: event => { trackPointer(event); expandHoveredPage(event); }
        });
    };

    ZSurveyEditorTools.prototype.openFlow = function () {
        this.refresh();
        const pages = [...this.pages.children].map((node, index) => ({
            node,
            entries: this.entries.filter(entry => entry.page === index + 1),
            rules: [...node.querySelectorAll('.page-jump')].map(jump => ({
                node: jump,
                condition: jump.querySelector('.jump-condition').value.trim(),
                target: jump.querySelector('.jump-target').value.trim()
            })).filter(rule => rule.condition || rule.target),
            buttons: [...node.querySelectorAll('input[name="blocks[].target"]')]
                .filter(input => input.value).map(input => ({
                    node: input.closest('.block'), target: input.value,
                    source: this.entries.find(entry => entry.node === input.closest('.block'))
                }))
        }));
        const routes = flowRoutes(pages, this.entries);
        const dialog = jQuery.dialogAdd({
            title: jQuery('<span>').text(this.text.flow).html(),
            text: this.tools.querySelector('.survey-flow-template').innerHTML,
            addclass: 'survey-flow-dialog', width: 'large', center: false, level: 'top'
        });
        if (!dialog) return;
        const content = dialog[0].querySelector('.survey-flow-pages');
        dialog[0].querySelector('.modal-header').append(dialog[0].querySelector('.survey-flow-view-controls'));
        dialog[0].querySelector('.modal-content').append(dialog[0].querySelector('.survey-flow-footer'));
        const edit = node => { dialog.modal('hide'); this.go(node); };
        const note = (parent, text, warning = false) => {
            const element = document.createElement('p');
            element.className = warning ? 'survey-flow-warning' : 'help-block';
            element.textContent = text;
            parent.append(element);
            return element;
        };
        // Each question's button in its page card, for "Go to other".
        const entryControls = new Map();
        const markDisabled = (control, entry) => {
            if (!entry?.disabled) return;
            control.classList.add('survey-flow-disabled');
            const label = document.createElement('span');
            label.className = 'survey-disabled-label';
            label.textContent = this.text.disabled;
            (control.querySelector('.survey-item-name') || control).append(label);
        };
        const cards = pages.map((page, index) => {
            const card = document.createElement('section');
            card.className = 'survey-flow-page';
            card.tabIndex = -1;
            card.setAttribute('aria-label', `${this.pageLabel(index + 1)}`);
            const header = document.createElement('header');
            const title = document.createElement('h4');
            title.textContent = `${this.pageLabel(index + 1)}`;
            header.append(title, button(this.text.flowEdit, () => edit(page.node)));
            card.append(header);
            const questions = document.createElement('details');
            const summary = document.createElement('summary');
            summary.textContent = `${this.text.flowQuestions} (${page.entries.length})`;
            questions.append(summary);
            page.entries.forEach(entry => {
                const control = button('', () => edit(entry.node));
                appendQuestionLabel(control, entry.name || this.text.unnamed, entry.title);
                markDisabled(control, entry);
                questions.append(control);
                entryControls.set(entry, {card, questions, control});
            });
            card.append(questions);
            if (page.node.querySelector('[name="page-options-is_stop_page"]')?.checked) note(card, this.text.flowNoNext);
            if (page.node.querySelector('[name="page-options-is_no_back"]')?.checked) note(card, this.text.flowNoBack);
            content.append(card);
            return card;
        });
        routes.forEach((edges, index) => {
            const list = document.createElement('ol');
            list.className = 'survey-flow-routes';
            edges.forEach(route => {
                const row = document.createElement('li');
                const source = document.createElement('div');
                source.className = 'survey-flow-source';
                if (route.kind === 'button') {
                    appendQuestionLabel(source, `${this.text.flowButton}: ${route.source?.name || this.text.unnamed}`, route.source?.title);
                    markDisabled(source, route.source);
                } else if (route.kind === 'rule') {
                    const condition = document.createElement('code');
                    condition.textContent = route.condition || this.text.flowAlways;
                    source.append(condition);
                } else {
                    source.textContent = pages[index].rules.length ? this.text.flowOtherwise : this.text.flowNext;
                }
                const destination = document.createElement('div');
                destination.className = 'survey-flow-destination';
                const label = route.terminal ? this.text[route.terminal]
                    : route.page ? `${this.pageLabel(route.page)}${route.entry ? ' · ' + route.entry.name : ''}`
                    : route.target || this.text.clear;
                if (route.page) {
                    const link = button(`→ ${label}`, () => {
                        cards[route.page - 1].scrollIntoView({block: 'nearest'});
                        cards[route.page - 1].focus({preventScroll: true});
                    });
                    markDisabled(link, route.entry);
                    destination.append(link);
                } else {
                    const terminal = document.createElement('strong');
                    terminal.textContent = `→ ${label}`;
                    destination.append(terminal);
                    if (route.terminal) note(destination, this.text[route.terminal + 'Description']);
                }
                if (route.issue) {
                    const warning = note(destination, route.issue === 'ambiguous'
                        ? this.text.duplicateDestinationFirst : this.text.missing, true);
                    // "Go to other": the other question with this name, in its page card.
                    const other = route.issue === 'ambiguous'
                        && this.entries.find(candidate => candidate.name === route.entry?.name && candidate !== route.entry);
                    if (other) {
                        const link = document.createElement('button');
                        link.type = 'button';
                        link.className = 'survey-go-to-other';
                        link.textContent = this.text.goToOther;
                        link.addEventListener('click', () => {
                            const place = entryControls.get(other);
                            if (!place) return;
                            place.questions.open = true;
                            place.control.scrollIntoView({block: 'center'});
                            place.control.focus({preventScroll: true});
                            // A short yellow highlight shows where it went.
                            const target = place.control;
                            target.classList.remove('survey-flow-flash');
                            void target.offsetWidth; // restart the highlight
                            target.classList.add('survey-flow-flash');
                            const done = event => {
                                if (event.animationName !== 'survey-flow-flash') return;
                                target.classList.remove('survey-flow-flash');
                                target.removeEventListener('animationend', done);
                            };
                            target.addEventListener('animationend', done);
                        });
                        warning.append(' ', link);
                    }
                }
                if (route.shadowed) {
                    row.classList.add('survey-flow-shadowed');
                    note(source, this.text.shadowed, true);
                }
                row.append(source, destination);
                list.append(row);
            });
            cards[index].append(list);
        });
        const graphPanel = dialog[0].querySelector('.survey-flow-graph');
        const graphButton = dialog[0].querySelector('.survey-flow-graph-view');
        const listButton = dialog[0].querySelector('.survey-flow-list-view');
        const canvas = dialog[0].querySelector('.survey-flow-graph-canvas');
        const status = dialog[0].querySelector('.survey-flow-graph-status');
        const zoomControls = dialog[0].querySelector('.survey-flow-graph-controls');
        let svg, scale = 1, drawing = false;
        const resize = next => {
            if (!svg) return;
            scale = Math.max(0.01, next);
            svg.style.width = svg.viewBox.baseVal.width * scale + 'px';
            svg.style.height = svg.viewBox.baseVal.height * scale + 'px';
        };
        const fit = (maxScale = Infinity) => {
            if (!svg) return;
            const style = getComputedStyle(canvas);
            const width = canvas.clientWidth - parseFloat(style.paddingLeft) - parseFloat(style.paddingRight);
            resize(Math.min(maxScale, width / svg.viewBox.baseVal.width));
        };
        const showList = () => {
            graphPanel.hidden = true;
            zoomControls.hidden = true;
            content.hidden = false;
            graphButton.setAttribute('aria-pressed', 'false');
            listButton.setAttribute('aria-pressed', 'true');
        };
        const showGraph = async () => {
            content.hidden = true;
            graphPanel.hidden = false;
            zoomControls.hidden = false;
            graphButton.setAttribute('aria-pressed', 'true');
            listButton.setAttribute('aria-pressed', 'false');
            if (svg || drawing) return;
            drawing = true;
            status.textContent = this.text.flowLoading;
            try {
                const Viz = await loadFlowViz(this.text.flowVizUrl);
                // Allow the loading state to paint before the synchronous layout.
                await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)));
                if (!dialog[0].isConnected) return;
                const result = Viz(flowDot(pages, routes, this.text), 'svg');
                const documentSvg = new DOMParser().parseFromString(result, 'image/svg+xml');
                if (documentSvg.querySelector('parsererror') || documentSvg.documentElement.localName !== 'svg') throw new Error('Invalid graph');
                svg = document.importNode(documentSvg.documentElement, true);
                svg.setAttribute('role', 'group');
                svg.setAttribute('aria-label', this.text.flow);
                pages.forEach((page, index) => {
                    const node = svg.querySelector(`#flow-page-${index + 1}`);
                    if (!node) return;
                    if (page.entries.some(entry => entry.disabled)) {
                        const labels = [...node.querySelectorAll('text')].slice(1);
                        page.entries.forEach((entry, questionIndex) => {
                            const label = labels[questionIndex];
                            if (!entry.disabled || !label) return;
                            label.setAttribute('fill', '#777777');
                            const suffix = ` [${this.text.disabled}]`;
                            label.textContent = label.textContent.slice(0, -suffix.length);
                            const badge = document.createElementNS('http://www.w3.org/2000/svg', 'tspan');
                            badge.setAttribute('font-size', '10');
                            badge.textContent = suffix;
                            label.append(badge);
                        });
                    }
                    node.setAttribute('tabindex', '0');
                    node.setAttribute('role', 'button');
                    node.setAttribute('aria-label', `${this.pageLabel(index + 1)}: ${page.entries.map(entry => (entry.name || this.text.unnamed) + (entry.disabled ? ` (${this.text.disabled})` : '')).join(', ')}`);
                    const select = () => {
                        showList();
                        cards[index].scrollIntoView({block: 'nearest'});
                        cards[index].focus({preventScroll: true});
                        // From the graph to Details: the page's card gets a short yellow highlight.
                        const card = cards[index];
                        card.classList.remove('survey-flow-card-flash');
                        void card.offsetWidth; // restart the highlight
                        card.classList.add('survey-flow-card-flash');
                        const done = event => {
                            if (event.animationName !== 'survey-page-flash' || event.target !== card) return;
                            card.classList.remove('survey-flow-card-flash');
                            card.removeEventListener('animationend', done);
                        };
                        card.addEventListener('animationend', done);
                    };
                    node.addEventListener('click', select);
                    node.addEventListener('keydown', event => {
                        if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); select(); }
                    });
                });
                routes.forEach((edges, index) => edges.forEach((route, edgeIndex) => {
                    const edge = svg.querySelector(`#flow-edge-${index}-${edgeIndex}`);
                    if (!edge) return;
                    edge.querySelector('title')?.remove();
                    const title = document.createElementNS('http://www.w3.org/2000/svg', 'title');
                    title.textContent = flowRouteLabel(route, pages[index], this.text)
                        + ' → ' + (route.terminal ? this.text[route.terminal] : route.target || `${this.pageLabel(route.page)}`)
                        + (route.issue ? ' · ' + this.text[route.issue] : '')
                        + (route.shadowed ? ' · ' + this.text.shadowed : '');
                    edge.prepend(title);
                }));
                canvas.replaceChildren(svg);
                status.textContent = '';
                // Fit wide graphs without enlarging the text of narrow graphs.
                fit(1);
            } catch (error) {
                console.warn('Survey flow graph could not be drawn', error);
                status.textContent = this.text.flowError;
            } finally {
                drawing = false;
            }
        };
        listButton.addEventListener('click', showList);
        graphButton.addEventListener('click', showGraph);
        dialog[0].querySelector('.survey-flow-zoom-in').addEventListener('click', () => resize(scale * 1.3));
        dialog[0].querySelector('.survey-flow-zoom-out').addEventListener('click', () => resize(scale / 1.3));
        dialog[0].querySelector('.survey-flow-fit').addEventListener('click', () => fit());
    };

    ZSurveyEditorTools.prototype.enhanceTarget = function (input) {
        if (input.dataset.surveyPicker) return;
        input.dataset.surveyPicker = 'true';
        input.readOnly = true;
        input.setAttribute('aria-haspopup', 'dialog');
        const open = () => {
            this.target = input;
            const dialog = jQuery.dialogAdd({
                title: jQuery('<span>').text(this.text.choose).html(),
                text: this.dialogTemplate.innerHTML,
                addclass: 'survey-destination-dialog',
                width: 640,
                center: false,
                level: 'top'
            });
            if (!dialog) return;
            this.dialog = dialog[0];
            // z.dialog wraps template content in .modal-body; keep the footer outside its padding.
            this.dialog.querySelector('.modal-content').append(
                this.dialog.querySelector('.survey-destination-footer'));
            this.destinationSearch = this.dialog.querySelector('#survey-destination-search');
            this.destinationSearch.addEventListener('input', () => this.renderDestinations());
            this.renderDestinations();
            this.destinationSearch.focus();
        };
        input.addEventListener('click', open);
        input.addEventListener('keydown', event => {
            if (event.key === 'Enter' || event.key === ' ') {
                event.preventDefault();
                open();
            }
        });
        // Page jumps have no Choose button: clicking the destination field opens the picker.
        // The same for a button question's Go to field.
        if (input.classList.contains('jump-target') || input.closest('.survey-button-goto')) return;
        const choose = button(this.text.choose, open);
        choose.setAttribute('aria-label', this.text.choose);
        choose.classList.add('survey-choose-destination');
        input.after(choose);
    };

    ZSurveyEditorTools.prototype.renderDestinations = function () {
        const list = this.dialog.querySelector('.survey-destination-options');
        list.replaceChildren();
        if (!this.target?.isConnected) {
            jQuery(this.dialog).modal('hide');
            return;
        }
        const select = value => {
            this.target.value = value;
            this.target.dispatchEvent(new Event('input', {bubbles: true}));
            this.target.dispatchEvent(new Event('change', {bubbles: true}));
            jQuery(this.dialog).modal('hide');
            this.target.focus();
            this.refresh();
        };
        // The serialized values are still the runtime's names and reserved actions.
        const actions = document.createElement('div');
        actions.className = 'survey-destination-actions';
        [
            ['', this.text.clear, this.text.clearDescription],
            ['stop', this.text.stop, this.text.stopDescription],
            ['submit', this.text.submit, this.text.submitDescription]
        ].forEach(([value, label, description]) => {
            if (!this.target.surveyDestinationFilter && matches({search: `${value} ${label} ${description}`}, this.destinationSearch.value)) {
                const control = button('', () => select(value));
                appendQuestionLabel(control, label, description);
                if (value === this.target.value.trim()) control.setAttribute('aria-current', 'true');
                actions.append(control);
            }
        });
        if (actions.children.length) list.append(actions);
        const groups = new Map();
        // Count before filtering so searching cannot hide an ambiguity.
        const names = counts(this.entries);
        destinations(this.entries)
            .filter(entry => !this.target.surveyDestinationFilter || this.target.surveyDestinationFilter(entry))
            .filter(entry => matches(entry, this.destinationSearch.value))
            .forEach(entry => {
                if (!groups.has(entry.page)) {
                    const section = document.createElement('section');
                    section.className = 'survey-destination-page';
                    const heading = document.createElement('h4');
                    heading.className = 'survey-destination-page-heading';
                    heading.textContent = `${this.pageLabel(entry.page)}`;
                    const questions = document.createElement('div');
                    questions.className = 'survey-destination-questions';
                    section.append(heading, questions);
                    list.append(section);
                    groups.set(entry.page, questions);
                }
                const control = button('', () => select(entry.name));
                appendQuestionLabel(control, entry.name, entry.title);
                if (entry.node.querySelector('input[name="blocks[].is_disabled"]:checked')) {
                    control.classList.add('is-disabled');
                    const disabled = document.createElement('span');
                    disabled.className = 'survey-disabled-label';
                    disabled.textContent = this.text.disabled;
                    control.querySelector('.survey-item-name').append(disabled);
                }
                if (names.get(entry.name) > 1) {
                    const warning = document.createElement('span');
                    warning.className = 'survey-destination-warning';
                    warning.textContent = this.entries.find(candidate => candidate.name === entry.name) === entry
                        ? this.text.duplicateDestinationFirst
                        : this.text.duplicateDestinationLater;
                    control.append(warning);
                }
                if (entry.name === this.target.value.trim()) {
                    control.setAttribute('aria-current', 'true');
                    const here = document.createElement('span');
                    here.className = 'survey-destination-here';
                    here.textContent = this.text.youAreHere;
                    control.append(here);
                }
                groups.get(entry.page).append(control);
            });
        if (!list.children.length) list.textContent = this.text.empty;
    };

    // Ticking "Disable question", "Hide from results", "Only editors can answer", or the page
    // options "No Next button" and "No Back button" asks for
    // confirmation first. The box stays unticked until OK; "Don't show this again" is remembered
    // in this browser.
    const confirmOptions = {
        'blocks[].is_disabled': {key: 'zotonic.survey.skipConfirmDisable', title: 'disableConfirmTitle', text: 'disableConfirm'},
        'blocks[].is_hide_result': {key: 'zotonic.survey.skipConfirmHideResult', title: 'hideResultConfirmTitle', text: 'hideResultConfirm'},
        'blocks[].is_editor_only': {key: 'zotonic.survey.skipConfirmEditorOnly', title: 'editorOnlyConfirmTitle', text: 'editorOnlyConfirm'},
        'page-options-is_stop_page': {key: 'zotonic.survey.skipConfirmNoNext', title: 'noNextConfirmTitle', text: 'noNextConfirm'},
        'page-options-is_no_back': {key: 'zotonic.survey.skipConfirmNoBack', title: 'noBackConfirmTitle', text: 'noBackConfirm'}
    };

    ZSurveyEditorTools.prototype.confirmOptionCheck = function (input) {
        const option = input.type === 'checkbox' && input.checked && confirmOptions[input.name];
        if (!option || input.dataset.surveyConfirmed) return;
        let skip = false;
        try { skip = window.localStorage.getItem(option.key) === '1'; } catch (e) { /* storage unavailable */ }
        if (skip) return;

        input.checked = false;
        const escape = value => jQuery('<span>').text(value || '').html();
        const id = 'survey-dont-show-' + Date.now();
        let dontShowAgain = false;
        window.z_dialog_confirm({
            title: escape(this.text[option.title]),
            text: `<p>${escape(this.text[option.text])}</p>`
                + `<div class="checkbox"><label><input type="checkbox" id="${id}"> ${escape(this.text.dontShowAgain)}</label></div>`,
            on_confirm: () => {
                if (dontShowAgain) {
                    try { window.localStorage.setItem(option.key, '1'); } catch (e) { /* storage unavailable */ }
                }
                input.checked = true;
                input.dataset.surveyConfirmed = '1';
                input.dispatchEvent(new Event('change', {bubbles: true}));
                delete input.dataset.surveyConfirmed;
            }
        });
        // Track the box while the dialog is open: it may be gone by the time OK is handled.
        document.getElementById(id)?.addEventListener('change', event => { dontShowAgain = event.target.checked; });
    };

    // A warning is shown in red like an error, but does not mark the input as invalid.
    ZSurveyEditorTools.prototype.message = function (input, message, error, warning) {
        let output = input.parentElement.querySelector(':scope > .survey-field-message');
        if (!output) {
            output = document.createElement('p');
            output.className = 'help-block survey-field-message';
            output.id = 'survey-message-' + input.id;
            input.parentElement.append(output);
            input.setAttribute('aria-describedby', [input.getAttribute('aria-describedby'), output.id].filter(Boolean).join(' '));
        }
        output.textContent = message;
        output.classList.toggle('text-danger', Boolean(error || warning));
        input.setAttribute('aria-invalid', error ? 'true' : 'false');
    };

    // A quiz question without a correct answer can't give points: the warning, or an empty string.
    ZSurveyEditorTools.prototype.quizWarning = function (entry) {
        const type = entry.node.querySelector('input.block-type')?.value;
        if (!['survey_thurstone', 'survey_matching', 'survey_short_answer', 'survey_long_answer'].includes(type) || entry.disabled
            || !entry.node.querySelector('input[name="blocks[].is_test"]:checked')) return '';
        if (type === 'survey_thurstone') {
            return entry.node.querySelector('input[name="blocks[].answers[].is_correct"]:checked')
                ? '' : this.text.quizNoCorrect;
        }
        if (type !== 'survey_matching') {
            return [...entry.node.querySelectorAll('input[name^="blocks[].test_answers[].words"]')]
                .some(field => /[^\s,]/.test(field.value)) ? '' : this.text.quizNoWords;
        }
        const hasPair = [...entry.node.querySelectorAll('textarea[name^="blocks[].matching"]')]
            .some(field => /^[^=\n]*\S[^=\n]*=.*\S/m.test(field.value));
        return hasPair ? '' : this.text.quizNoPairs;
    };

    // Show the warning in the question: under the line about correct answers, or for a matching
    // question under the pairs (of every language).
    ZSurveyEditorTools.prototype.showQuizWarning = function (entry, message) {
        const shown = [...entry.node.querySelectorAll('.survey-quiz-warning')];
        if (!message) {
            shown.forEach(element => element.remove());
            return;
        }
        if (shown.length) return;
        const create = () => {
            const element = document.createElement('p');
            element.className = 'help-block text-danger survey-quiz-warning';
            const icon = document.createElement('span');
            icon.className = 'fa fa-exclamation-triangle';
            icon.setAttribute('aria-hidden', 'true');
            element.append(icon, ' ', message);
            return element;
        };
        entry.node.querySelector('.survey-answers-help.test-controls')?.after(create());
        entry.node.querySelectorAll('.survey-quiz-area').forEach(area => area.prepend(create()));
    };

    ZSurveyEditorTools.prototype.renderConditionQuestions = function (input, entries) {
        this.conditionQuestionRows ||= new WeakMap();
        const rows = entries.map(({node, name, title, page}) => ({node, name, title, page}));
        const previous = this.conditionQuestionRows.get(input);
        if (previous?.length === rows.length && rows.every((row, index) =>
            ['node', 'name', 'title', 'page'].every(key => row[key] === previous[index][key]))) return;
        this.conditionQuestionRows.set(input, rows);
        input.parentElement.querySelector(':scope > .survey-condition-questions')?.remove();
        if (!rows.length) return;
        const group = document.createElement('div');
        group.className = 'survey-condition-questions';
        const label = document.createElement('span');
        label.className = 'survey-condition-questions-label';
        label.textContent = this.text.questionsUsed;
        group.append(label);
        rows.forEach(entry => {
            const control = button('', () => this.go(entry.node));
            appendQuestionLabel(control, `${this.pageLabel(entry.page)} · ${entry.name}`, entry.title);
            group.append(control);
        });
        input.parentElement.append(group);
    };

    ZSurveyEditorTools.prototype.renderProblems = function () {
        const problems = [];
        const add = (input, message) => problems.push({input, message});
        const names = counts(this.entries);
        // Warnings about a question itself, shown under it in the outline.
        const questionWarnings = new Map();
        const warn = (entry, message) => {
            if (!questionWarnings.has(entry.node)) questionWarnings.set(entry.node, []);
            questionWarnings.get(entry.node).push(message);
        };
        const questionsByName = new Map();
        this.entries.forEach(entry => {
            if (!questionsByName.has(entry.name)) questionsByName.set(entry.name, []);
            questionsByName.get(entry.name).push(entry);
        });
        this.entries.forEach(entry => {
            const input = entry.node.querySelector('input.block-name');
            const duplicate = names.get(entry.name) > 1
                ? (this.entries.find(candidate => candidate.name === entry.name) === entry
                    ? this.text.duplicateFirst : this.text.duplicateLater)
                : '';
            if (input) {
                const hint = isQuestionIdentifier(entry.name) ? '' : this.text.identifierHint;
                // Advisory only: existing names and saving remain supported.
                this.message(input, [duplicate, hint].filter(Boolean).join(' '), false, Boolean(duplicate || hint));
                // A duplicate links to the other question with the same name: a later occurrence to
                // the first one, the first occurrence to the next one.
                const same = duplicate ? this.entries.filter(candidate => candidate.name === entry.name) : [];
                const otherEntry = same[0] === entry ? same[1] : same[0];
                if (otherEntry) {
                    const other = document.createElement('button');
                    other.type = 'button';
                    other.className = 'survey-go-to-other';
                    other.textContent = this.text.goToOther;
                    other.addEventListener('click', () => this.go(otherEntry.node));
                    // One text item with the link, so it flows after the words.
                    const output = input.parentElement.querySelector(':scope > .survey-field-message');
                    if (output) {
                        const text = document.createElement('span');
                        text.append(output.textContent, ' ', other);
                        output.replaceChildren(text);
                    }
                }
                if (hint) { add(input, hint); warn(entry, hint); }
            }
            if (duplicate) { add(input || entry.node, duplicate); warn(entry, duplicate); }
            if (['stop', 'submit'].includes(entry.name)) { add(entry.node, this.text.reserved); warn(entry, this.text.reserved); }
            const quiz = this.quizWarning(entry);
            this.showQuizWarning(entry, quiz);
            if (quiz) { add(entry.node, quiz); warn(entry, quiz); }
        });
        this.questionWarnings = questionWarnings;
        this.updateOutlineWarnings();
        this.pages.querySelectorAll(targetSelector).forEach(input => {
            const name = input.value.trim();
            const required = !input.classList.contains('jump-target')
                || Boolean(input.closest('.page-jump')?.querySelector('.jump-condition')?.value.trim());
            const issue = !name && required ? 'missingDestination' : targetIssue(this.entries, name);
            this.message(input, issue ? this.text[issue] : '', Boolean(issue));
            if (issue) add(input, name ? `${name}: ${this.text[issue]}` : this.text[issue]);
        });
        this.pages.querySelectorAll('.jump-list').forEach(list => {
            let unconditional = false;
            list.querySelectorAll('.jump-condition').forEach(input => {
                const target = input.closest('.page-jump').querySelector('.jump-target').value.trim();
                const result = this.cache.get(input.value);
                const messages = [];
                if (unconditional) messages.push(this.text.shadowed);
                if (input.value.trim()) {
                    (result?.diagnostics || []).forEach(diagnostic => {
                        const key = {syntax: 'syntax', unknown_filter: 'unknownFilter', filter_arguments: 'filterArguments', too_long: 'tooLong'}[diagnostic.code];
                        messages.push(`${this.text[key] || this.text.syntax}${diagnostic.detail ? ': ' + diagnostic.detail : ''}`);
                    });
                    (result?.variables || []).filter(name => !names.has(name)).forEach(name => {
                        messages.push(`${this.text.unknownVariable}: ${name}`);
                    });
                }
                messages.forEach(message => add(input, message));
                const status = !input.value.trim() ? (target ? this.text.unconditional : '')
                    : result?.status === 'ok' ? this.text.valid
                    : result?.status === 'unavailable' ? this.text.unavailable : this.text.pending;
                this.message(input, messages.join(' ') || status, result?.status === 'error');
                this.renderConditionQuestions(input, [...new Set(result?.variables || [])]
                    .flatMap(name => questionsByName.get(name) || []));
                if (!input.value.trim() && target) unconditional = true;
            });
        });
        const list = this.tools.querySelector('.survey-problem-list');
        list.replaceChildren(...problems.map(({input, message}) => {
            const item = document.createElement('li');
            const control = button('', () => this.go(input));
            const page = document.createElement('span');
            page.className = 'survey-problem-page';
            page.textContent = `${this.pageLabel(this.pageNumber(input))}`;
            control.append(page);
            const entry = this.entries.find(candidate => candidate.node === input.closest('.block'));
            if (entry) {
                appendQuestionLabel(control, entry.name || this.text.unnamed, entry.title);
            } else {
                const jump = input.closest('.page-jump');
                const target = jump?.querySelector('.jump-target').value.trim();
                appendQuestionLabel(control, this.text.pageJump, target ? `→ ${target}` : '');
            }
            const detail = document.createElement('span');
            detail.className = 'survey-problem-detail';
            detail.textContent = message;
            control.append(detail);
            item.append(control);
            return item;
        }));
        const problemCount = this.tools.querySelector('.survey-problem-count');
        problemCount.textContent = problems.length;
        problemCount.hidden = !problems.length;
        // No problems: no Problems bar under the outline and no alert in the folded outline's icons.
        const problemsBar = this.tools.querySelector('.survey-problems');
        if (problemsBar) {
            problemsBar.hidden = !problems.length;
            if (!problems.length) problemsBar.open = false;
        }
        const railProblems = this.root.querySelector('.survey-rail-problems');
        if (railProblems) railProblems.hidden = !problems.length;
        const railCount = this.root.querySelector('.survey-rail-count');
        if (railCount) {
            railCount.textContent = problems.length;
            railCount.hidden = !problems.length;
        }
        // The alert with the number in the outline's top line, only when there are problems.
        const outlineProblems = this.tools.querySelector('.survey-outline-problems');
        if (outlineProblems) {
            outlineProblems.querySelector('.survey-outline-problem-count').textContent = problems.length;
            outlineProblems.hidden = !problems.length;
        }
        const results = [...this.pages.querySelectorAll('.jump-condition')]
            .filter(input => input.value.trim()).map(input => this.cache.get(input.value));
        this.tools.querySelector('.survey-validation-status').textContent = results.some(result => result?.status === 'unavailable')
            ? this.text.unavailable : results.some(result => !result || result.status === 'pending') ? this.text.pending : '';
    };

    ZSurveyEditorTools.prototype.validateConditions = async function () {
        const expressions = [...new Set([...this.pages.querySelectorAll('.jump-condition')]
            .map(input => input.value).filter(value => value.trim() && !this.cache.has(value)))];
        if (!expressions.length) return;
        const batch = expressions.slice(0, 128);
        const request = batch.filter(expression => {
            if (new TextEncoder().encode(expression).length > 4096) {
                this.cache.set(expression, {status: 'error', diagnostics: [{code: 'too_long'}]});
                return false;
            }
            this.cache.set(expression, {status: 'pending'});
            return true;
        });
        // Capture the cache so a manual recheck cannot be overwritten by an older reply.
        const cache = this.cache;
        try {
            if (request.length) {
                await cotonic.ready;
                const response = await cotonic.broker.call(
                    `bridge/origin/model/survey_editor/get/validate/${this.root.dataset.surveyId}`,
                    {expressions: request}, {timeout: 15000});
                if (response.payload.status !== 'ok') throw new Error('validation unavailable');
                request.forEach((expression, index) => cache.set(expression, response.payload.result[index]));
            }
        } catch (_) {
            request.forEach(expression => cache.set(expression, {status: 'unavailable'}));
        }
        if (!this.root.isConnected) return;
        this.renderProblems();
        this.renderIncomingJumps();
        this.updateOutlineReferences();
        if (expressions.length > batch.length) this.validateConditions();
    };

    if (typeof module !== 'undefined' && module.exports) {
        module.exports = {destinations, incomingJumps, incomingConditions, deletionConditions, renamedJumpTargets, renameCondition, targetIssue, matches, isQuestionIdentifier, outlineScrollSpeed, flowRoutes, flowDot};
    } else {
        window.ZSurveyEditorTools = ZSurveyEditorTools;
    }
}());
