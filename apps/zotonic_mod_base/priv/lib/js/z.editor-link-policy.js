// Copyright 2026 Marc Worrell. Apache-2.0.
// Form-scoped pending approvals. The server independently authorizes and sanitizes
// the submitted list; rel attributes and these UI controls are never authority.
(function () {
    'use strict';
    if (window.z_editor_link_policy) return;
    const configurations = new Map();
    const forms = new WeakMap();
    let helpSequence = 0;
    const normalize = value => String(value || '').trim();
    const tokens = rel => String(rel || '').toLowerCase().split(/\s+/).filter(Boolean);

    function forField(textarea) {
        const form = textarea.form;
        if (!form) return null;
        if (forms.has(form)) return forms.get(form);
        const id = textarea.dataset.id || form.dataset.id || form.elements.namedItem('id')?.value || '';
        const defaults = configurations.get(String(id));
        if (!defaults) return null;
        // A newly opened translation form can be newer than the overview page.
        const config = form.dataset.linkPolicy
            ? { ...defaults, ...JSON.parse(form.dataset.linkPolicy) }
            : defaults;
        const approved = new Set(config.urls.map(normalize));
        const decided = new Set(approved);
        let resetVersion = 0;
        let revision = 0;
        const revisions = new Map();
        let createdField;
        form.addEventListener('reset', () => {
            approved.clear(); decided.clear();
            config.urls.map(normalize).forEach(url => { approved.add(url); decided.add(url); });
            createdField?.remove(); createdField = undefined;
            resetVersion++;
            revisions.clear();
            form.dispatchEvent(new CustomEvent('z:linkPolicyChange'));
        });
        const external = href => {
            href = normalize(href);
            // Match the server's conservative HTTP classification. Browsers
            // accept backslashes and incomplete schemes; do not exempt those
            // as local merely because URL resolves them against this page.
            if (!/^(?:https?:|[/\\]{2})/i.test(href)) return false;
            if (!/^(?:https?:)?\/\/[^/\\?#\s]+/i.test(href)) return true;
            try {
                const url = new URL(href, window.location.href);
                const hosts = [window.location.host, ...(config.hosts || [])];
                return ['http:', 'https:'].includes(url.protocol) && !hosts.includes(url.host);
            } catch (_) { return true; }
        };
        const follows = href => !external(href) || approved.has(normalize(href));
        const initialFollow = href => follows(href) || (config.can_approve && !config.nofollow);
        function set(href, follow) {
            href = normalize(href);
            const before = { follow: approved.has(href), decided: decided.has(href), revision: revisions.get(href) || 0 };
            decided.add(href);
            if (!config.can_approve || !external(href)) return;
            const after = { follow, decided: true, revision: ++revision };
            revisions.set(href, after.revision);
            if (before.follow !== follow) write(href, follow);
            return { href, before, after, version: resetVersion };
        }
        function write(href, follow) {
            if (follow) approved.add(href); else approved.delete(href);
            let field = form.querySelector('[name="link_follow_url_list"]');
            if (!field) {
                field = document.createElement('textarea');
                field.name = 'link_follow_url_list'; field.hidden = true;
                form.append(field);
                createdField = field;
            }
            field.value = [...approved].sort().join('\n');
            field.dispatchEvent(new Event('change', { bubbles: true }));
            form.dispatchEvent(new CustomEvent('z:linkPolicyChange'));
        }
        function rel(href, previous, target, follow = follows(href)) {
            const result = tokens(previous).filter(t => !['nofollow', 'noreferrer', 'follow', 'opener', 'referrer'].includes(t));
            if (external(href)) {
                if (!follow) result.push('nofollow');
                if (config.noreferrer) result.push('noreferrer');
            }
            if (target) result.push('noopener');
            return [...new Set(result)].join(' ');
        }
        function prepare(html, pasted = false, change = set) {
            const template = document.createElement('template');
            template.innerHTML = html;
            template.content.querySelectorAll('a[href]').forEach(a => {
                const href = normalize(a.getAttribute('href'));
                if (pasted && !decided.has(href) && !config.nofollow) change(href, true);
                decided.add(href);
                const value = rel(a.getAttribute('href'), a.getAttribute('rel'), a.getAttribute('target'));
                if (value) a.setAttribute('rel', value); else a.removeAttribute('rel');
            });
            return template.innerHTML;
        }
        function status(href, follow = follows(href)) {
            return !external(href) ? config.labels.local : follow ? config.labels.follow : config.labels.nofollow;
        }
        // Each editor records its own decisions in native undo history. Revision
        // checks prevent its undo from overwriting a later decision in another
        // translation/editor. Deleting a link alone never changes approval.
        function history() {
            let pending = [];
            const change = (href, follow) => {
                const delta = set(href, follow);
                if (delta) pending.push(delta);
            };
            return {
                set: change,
                prepare: html => prepare(html, true, change),
                hasPending: () => pending.some(delta => delta.version === resetVersion),
                capture(links) {
                    links.forEach(({ href }) => {
                        href = normalize(href);
                        if (!decided.has(href) && !config.nofollow) change(href, true);
                        decided.add(href);
                    });
                    const changes = pending.filter(delta => delta.version === resetVersion);
                    pending = [];
                    return changes;
                },
                apply(changes, reverse = false) {
                    const ordered = reverse ? [...changes].reverse() : changes;
                    ordered.forEach(({ href, before, after, version }) => {
                        const [from, to] = reverse ? [after, before] : [before, after];
                        if (version !== resetVersion || (revisions.get(href) || 0) !== from.revision) return;
                        revisions.set(href, to.revision);
                        if (to.decided) decided.add(href); else decided.delete(href);
                        if (approved.has(href) !== to.follow) write(href, to.follow);
                    });
                }
            };
        }
        const state = { ...config, follows, initialFollow, external, set, rel, prepare, status, history };
        forms.set(form, state);
        return state;
    }

    // Extend the bundled TinyMCE 5 link dialog, retaining its URL picker, anchor
    // lists, title, target, and selection handling. Other dialogs pass through.
    function tinyMCE(editor, textarea) {
        const state = forField(textarea);
        if (!state) return;
        editor.on('BeforeSetContent', event => {
            // Only initialize policy markers once. Undo restores the previous
            // markers and must not be rewritten using today's pending list.
            if (!editor.initialized && !event.paste) event.content = state.prepare(event.content);
        });
        const history = state.history();
        let current = [];
        editor.on('PastePreProcess', event => { event.content = history.prepare(event.content); });
        editor.on('AddUndo', event => {
            const changes = history.capture([...editor.getBody().querySelectorAll('a[href]')].map(a => ({
                href: a.getAttribute('href')
            })));
            const previous = event.lastLevel?.linkPolicy || [];
            current = changes.length ? [...previous, ...changes] : previous;
            event.level.linkPolicy = current;
        });
        editor.on('Undo Redo', event => {
            const target = event.level.linkPolicy || [];
            let common = 0;
            while (common < current.length && common < target.length && current[common] === target[common]) common++;
            history.apply(current.slice(common), true);
            history.apply(target.slice(common));
            current = target;
        });
        editor.on('ClearUndos', () => { current = []; });
        editor.on('init', () => extendTinyDialog(editor, state, history));
    }

    function extendTinyDialog(editor, state, history) {
        const open = editor.windowManager.open;
        editor.windowManager.open = function (spec, ...args) {
            if (spec.title !== 'Insert/Edit Link' || !spec.initialData?.url) return open.call(this, spec, ...args);
            const href = spec.initialData.url.value;
            const selected = editor.dom.getParent(editor.selection.getNode(), 'a[href]');
            const follow = selected ? state.follows(href) : state.initialFollow(href);
            const originalChange = spec.onChange;
            const originalSubmit = spec.onSubmit;
            const items = [...spec.body.items];
            const helpId = `z-link-policy-help-${++helpSequence}`;
            if (state.can_approve) items.push(
                { type: 'checkbox', name: 'followUrl', label: state.labels.allow },
                { type: 'htmlpanel', html: `<p id="${helpId}" class="z-link-policy-help">${editor.dom.encode(state.labels.scope)}</p>` }
            );
            else items.push({ type: 'htmlpanel', html: '<p>' + editor.dom.encode(state.status(href)) + '</p>' });
            const dialog = open.call(this, {
                ...spec, body: { ...spec.body, items }, initialData: { ...spec.initialData, followUrl: follow },
                onChange(api, event) {
                    originalChange?.(api, event);
                    if (event.name === 'url' && state.can_approve) {
                        const url = api.getData().url.value;
                        api.setData({ followUrl: url === href && selected ? state.follows(url) : state.initialFollow(url) });
                    }
                },
                onSubmit(api) {
                    const data = api.getData();
                    const url = data.url.value;
                    const allow = state.can_approve ? data.followUrl : state.follows(url);
                    editor.undoManager.add();
                    history.set(url, allow);
                    // TinyMCE omits rel from getData when no rel-list control
                    // is configured. Supply it to the original submit handler.
                    const rel = state.rel(url, data.rel ?? spec.initialData.rel, data.target, allow);
                    originalSubmit({ ...api, getData: () => ({ ...api.getData(), rel }) });
                }
            }, ...args);
            const help = document.getElementById(helpId);
            const checkboxLabel = [...(help?.closest('[role="dialog"]')?.querySelectorAll('label.tox-checkbox') || [])]
                .find(label => label.textContent.trim() === state.labels.allow);
            checkboxLabel?.querySelector('input')?.setAttribute('aria-describedby', helpId);
            return dialog;
        };
        editor.on('remove', () => { editor.windowManager.open = open; });
    }

    window.z_editor_link_policy = {
        configure: (config, labels) => configurations.set(String(config.id || ''), { ...config, labels }),
        forField, tinyMCE
    };
})();
