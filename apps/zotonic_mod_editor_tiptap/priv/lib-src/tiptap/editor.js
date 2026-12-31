// Copyright 2026 Marc Worrell. Apache-2.0.
import { Editor, Extension, Node, Mark } from '@tiptap/core';
import { closeHistory, isHistoryTransaction } from '@tiptap/pm/history';
import { NodeSelection, Plugin } from '@tiptap/pm/state';
import { Step, StepResult } from '@tiptap/pm/transform';
import { importHTML, exportHTML, cleanPaste, safeUrl } from './content.js';
import { extensions, rememberSelection, restoreSelection } from './extensions.js';
import { toolbar } from './toolbar.js';
import { menubar } from './menubar.js';
import { contextMenu } from './context-menu.js';
import { isMenuOpen } from './menu.js';
import { openSearch } from './search.js';
import { toggleSource, syncSource } from './source-view.js';
import { tableProperties, cellProperties } from './table-properties.js';

// A document-neutral step keeps approval decisions in ProseMirror's own undo
// groups, including paste and grouped typing. Applying a step is pure; the
// transaction listener updates the form after the editor accepts the change.
class LinkPolicyStep extends Step {
    constructor(changes, reverse = false) { super(); this.changes = changes; this.reverse = reverse; }
    apply(doc) { return StepResult.ok(doc); }
    invert() { return new LinkPolicyStep(this.changes, !this.reverse); }
    map() { return this; }
    toJSON() { return { stepType: 'zLinkPolicy', changes: this.changes, reverse: this.reverse }; }
    static fromJSON(_schema, json) { return new LinkPolicyStep(json.changes, json.reverse); }
}
Step.jsonID('zLinkPolicy', LinkPolicyStep);

function linkPolicyExtension(history) {
    return Extension.create({
        name: 'zLinkPolicy',
        addProseMirrorPlugins() {
            return [new Plugin({
                appendTransaction(transactions, _old, state) {
                    if ((!transactions.some(tr => tr.docChanged) && !history.hasPending())
                        || transactions.some(tr => isHistoryTransaction(tr)
                            || tr.steps.some(step => step instanceof LinkPolicyStep))) return null;
                    const links = [];
                    state.doc.descendants(node => node.marks.forEach(mark => {
                        if (mark.type.name === 'link') links.push(mark.attrs);
                    }));
                    const changes = history.capture(links);
                    return changes.length ? state.tr.step(new LinkPolicyStep(changes)) : null;
                }
            })];
        }
    });
}

function install() {
    const records = new Map();
    const pending = new Set();
    const selector = 'textarea.z_editor-init, textarea.z_editor, textarea.tinymce-init, textarea.do_zeditor';
    let settings = { labels: {}, mediaPreviewUrl: '/admin/media/preview/__ID__' };
    let linkRequest;
    let mediaRequest;
    let propsRequest;
    let fullscreen;
    let sequence = 0;
    const label = key => settings.labels[key] || key;
    const observer = window.IntersectionObserver ? new IntersectionObserver(entries => {
        entries.filter(entry => entry.isIntersecting).forEach(entry => mount(entry.target));
    }, { rootMargin: '200px' }) : null;

    function roots(root) {
        if (!root) return [document];
        if (typeof root === 'string') return [...document.querySelectorAll(root)];
        if (root.nodeType) return [root];
        return Array.from(root);
    }

    function fields(root) {
        return [...new Set(roots(root).flatMap(el => [
            ...(el.matches?.(selector) ? [el] : []), ...el.querySelectorAll(selector)
        ]))];
    }

    function selected(root) {
        const containers = roots(root);
        return [...records.values()].filter(record => containers.some(el => el === record.textarea || el.contains(record.textarea)));
    }

    function profile(textarea) {
        const key = textarea.closest('[data-editor-profile]')?.dataset.editorProfile || 'normal';
        const profiles = window.z_editor_tiptap_config || {};
        return { ...profiles.default, ...(Object.hasOwn(profiles, key) ? profiles[key] : profiles.normal) };
    }

    function live(record) {
        return record && records.get(record.textarea) === record && record.textarea.isConnected && !record.editor.isDestroyed;
    }

    function signal(record) {
        record.dirty = true;
        record.shell.querySelector('.z-tiptap-error')?.remove();
        record.editor.view.dom.removeAttribute('aria-invalid');
        const form = record.textarea.form;
        if (window.jQuery && form) window.jQuery(form).trigger('z:editorChange');
        else record.textarea.dispatchEvent(new CustomEvent('z:editorChange', { bubbles: true }));
    }

    // Loads HTML into an editor the same way as the saved content of the textarea.
    function load(record, html) {
        const prepared = record.linkPolicy ? record.linkPolicy.prepare(html) : html;
        record.editor.commands.setContent(importHTML(prepared), { emitUpdate: true });
    }

    function save(record) {
        if (record.source) syncSource(record, html => load(record, html));
        if (record.dirty) record.textarea.value = exportHTML(record.editor);
    }

    function context(record) {
        const textarea = record.textarea;
        return {
            rsc_id: textarea.dataset.id || textarea.form?.dataset.id || textarea.form?.elements.namedItem('id')?.value,
            language: textarea.getAttribute('lang') || textarea.closest('[lang]')?.getAttribute('lang')
        };
    }

    function selectLink(record) {
        if (!live(record)) return;
        rememberSelection(record.editor);
        linkRequest = record;
        window.z_event('zlink', context(record));
    }

    function dropMedia(record, event) {
        const uploader = window.z_fileuploader;
        if (!uploader?.filesIn(event)) return false;
        if (!record.editor.isEditable) {
            event.preventDefault(); event.stopPropagation(); return true;
        }
        return uploader.editorDrop({event, host: record.shell, pageId: context(record).rsc_id,
            reserve() {
                const editor = record.editor;
                const point = editor.view.posAtCoords({left: event.clientX, top: event.clientY});
                if (!point) return null;
                const anchors = Array.from(event.dataTransfer.files, () => ({pos: point.pos, valid: true}));
                let inserting = null;
                const map = ({transaction}) => anchors.forEach((anchor, index) => {
                    const mapped = transaction.mapping.mapResult(anchor.pos, inserting !== null && index < inserting ? -1 : 1);
                    anchor.pos = mapped.pos;
                    if (inserting === null && mapped.deletedAcross) anchor.valid = false;
                    if (anchor.mediaPos !== undefined) {
                        const media = transaction.mapping.mapResult(anchor.mediaPos, 1);
                        anchor.mediaPos = media.deleted ? undefined : media.pos;
                    }
                });
                const dispose = () => editor.off('transaction', map);
                editor.on('transaction', map);
                editor.on('destroy', dispose);
                return {
                    insert(id, index) {
                        const anchor = anchors[index];
                        if (!live(record) || !editor.isEditable || !anchor.valid) return false;
                        // Inserting a block inside a paragraph can split that paragraph.
                        // On retry, prefer the next inserted sibling over the mapped split boundary.
                        let pos = anchor.pos;
                        const next = anchors.slice(index + 1).find(item => item.mediaPos !== undefined);
                        if (next) pos = next.mediaPos;
                        inserting = index;
                        try {
                            const inserted = editor.commands.insertContentAt(pos, {
                                type: 'zotonicMedia', attrs: {id: String(id), options: {align: 'block', size: 'large'}}
                            }, {updateSelection: false});
                            // Track this occurrence, not its resource id: users can copy
                            // the same media elsewhere while earlier files await retry.
                            if (inserted) editor.state.doc.descendants((node, nodePos) => {
                                if (node.type.name === 'zotonicMedia' && node.attrs.id === String(id)) anchor.mediaPos = nodePos;
                            });
                            return inserted;
                        } finally { inserting = null; }
                    },
                    dispose() { dispose(); editor.off('destroy', dispose); }
                };
            }
        });
    }

    function selectMedia(record) {
        if (!live(record)) return;
        if (record.editor.state.selection instanceof NodeSelection
            && record.editor.state.selection.node.type.name === 'zotonicMedia') {
            mediaProperties(record.editor);
            return;
        }
        rememberSelection(record.editor);
        mediaRequest = record;
        window.z_event('zmedia', { ...context(record), is_zmedia: 1 });
    }

    function mediaProperties(editor) {
        const record = [...records.values()].find(item => item.editor === editor);
        if (!live(record) || !editor.isActive('zotonicMedia')) return;
        rememberSelection(editor);
        propsRequest = { record, token: String(++sequence) };
        const { id, options } = editor.getAttributes('zotonicMedia');
        window.z_notify('media_props', {
            z_delegate: 'mod_editor_tiptap', id,
            options: JSON.stringify(options), request_id: propsRequest.token
        });
    }

    function linkDone(value) {
        const record = linkRequest;
        linkRequest = null;
        if (!live(record) || !record.editor.isEditable) return;
        const href = safeUrl(value.url_language || value.url);
        if (!href) return;
        const decoder = document.createElement('textarea');
        decoder.innerHTML = value.title_language || value.title || href;
        restoreSelection(record.editor);
        const chain = record.editor.chain().focus();
        if (record.editor.state.selection.empty) {
            chain.insertContent({ type: 'text', text: decoder.value, marks: [{ type: 'link', attrs: { href } }] }).run();
        } else chain.setLink({ href }).run();
    }

    function mediaDone(value) {
        const record = mediaRequest;
        mediaRequest = null;
        if (!live(record) || !record.editor.isEditable || !/^\d+$/.test(String(value.object_id))) return;
        restoreSelection(record.editor);
        record.editor.chain().focus().insertContent({
            type: 'zotonicMedia',
            attrs: {
                id: String(value.object_id),
                options: { align: value.is_document ? 'left' : 'block', size: value.is_document ? 'small' : 'large' }
            }
        }).run();
    }

    function propertyForm(event) {
        const form = event.target.closest?.('form[data-tiptap-media-request]');
        if (!form) return;
        const remove = event.type === 'click' && event.target.closest('[name="delete"]');
        if (event.type !== 'submit' && !remove) return;
        event.preventDefault();
        event.stopImmediatePropagation();
        if (!propsRequest || form.dataset.tiptapMediaRequest !== propsRequest.token) return;
        const { record } = propsRequest;
        propsRequest = null;
        if (!live(record) || !record.editor.isEditable) { window.z_dialog_close(); return; }
        const editor = record.editor;
        restoreSelection(editor);
        if (!editor.isActive('zotonicMedia')) return;
        if (remove) editor.chain().focus().deleteSelection().run();
        else {
            const data = new FormData(form);
            const options = { ...editor.getAttributes('zotonicMedia').options };
            for (const key of ['caption', 'align', 'size', 'crop', 'class', 'link', 'link_new', 'link_url']) {
                if (form.elements.namedItem(key)) options[key] = data.get(key) || '';
            }
            options.link_url = safeUrl(options.link_url);
            editor.chain().focus().updateAttributes('zotonicMedia', { options }).run();
        }
        window.z_dialog_close();
    }

    function editLink(record) {
        if (record.panel) { record.panel.remove(); record.panel = null; }
        rememberSelection(record.editor);
        const panel = document.createElement('div');
        panel.className = 'z-tiptap-link-panel';
        panel.setAttribute('role', 'group');
        panel.setAttribute('aria-label', label('link'));
        const heading = document.createElement('strong');
        heading.className = 'z-tiptap-link-heading';
        heading.textContent = label('link');
        panel.append(heading);
        const input = document.createElement('input');
        input.type = 'text';
        input.setAttribute('aria-label', label('url'));
        input.placeholder = label('url');
        input.value = record.editor.getAttributes('link').href || '';
        const policy = record.linkPolicy;
        const originalHref = input.value;
        const approval = document.createElement('input');
        approval.type = 'checkbox';
        approval.checked = policy ? (originalHref ? policy.follows(originalHref) : policy.initialFollow('')) : false;
        const status = document.createElement('p');
        status.className = 'z-tiptap-link-status';
        status.setAttribute('role', 'status');
        const statusLabel = document.createElement('strong');
        statusLabel.textContent = policy?.labels.status;
        const statusValue = document.createElement('span');
        status.append(statusLabel, document.createTextNode(' '), statusValue);
        const refreshLink = () => {
            if (!policy) return;
            approval.disabled = !policy.external(input.value);
            status.hidden = !input.value.trim();
            statusValue.textContent = status.hidden ? ''
                : policy.status(input.value, policy.can_approve ? approval.checked : policy.follows(input.value));
        };
        approval.addEventListener('change', refreshLink);
        input.addEventListener('input', () => {
            if (policy) approval.checked = input.value === originalHref && originalHref
                ? policy.follows(input.value) : policy.initialFollow(input.value);
            refreshLink();
        });
        const close = () => { panel.remove(); record.panel = null; restoreSelection(record.editor); record.editor.commands.focus(); };
        const apply = () => {
            const href = safeUrl(input.value);
            if (input.value.trim() && !href) {
                input.setCustomValidity(label('invalidUrl')); input.reportValidity(); return;
            }
            restoreSelection(record.editor);
            const current = record.editor.getAttributes('link');
            const follow = policy?.can_approve ? approval.checked : policy?.follows(href);
            if (href && policy) record.linkHistory.set(href, follow);
            const attrs = { ...current, href,
                rel: policy ? policy.rel(href, current.rel, current.target, follow) : current.rel };
            const chain = record.editor.chain().focus().extendMarkRange('link')
                .command(({ tr }) => { closeHistory(tr); return true; });
            if (!href) chain.unsetLink().run();
            else if (record.editor.state.selection.empty && !record.editor.isActive('link')) {
                chain.insertContent({ type: 'text', text: href, marks: [{ type: 'link', attrs }] }).run();
            } else chain.setLink(attrs).run();
            panel.remove(); record.panel = null;
        };
        input.addEventListener('input', () => input.setCustomValidity(''));
        input.addEventListener('keydown', event => {
            if (event.key === 'Enter') { event.preventDefault(); apply(); }
            if (event.key === 'Escape') { event.preventDefault(); close(); }
        });
        panel.append(input);
        if (policy) {
            refreshLink();
            panel.append(status);
            if (policy.can_approve) {
                const group = document.createElement('div');
                group.className = 'z-tiptap-link-approval';
                const label = document.createElement('label');
                label.append(approval, document.createTextNode(policy.labels.allow));
                const scope = document.createElement('p');
                scope.id = `${record.textarea.id}-link-policy-help`;
                scope.className = 'z-link-policy-help';
                scope.textContent = policy.labels.scope;
                approval.setAttribute('aria-describedby', scope.id);
                group.append(label, scope);
                panel.append(group);
            }
        }
        for (const [key, action] of [['apply', apply], ['cancel', close]]) {
            const button = document.createElement('button');
            button.type = 'button'; button.textContent = label(key);
            button.addEventListener('click', action); panel.append(button);
        }
        record.toolbar.after(panel);
        record.panel = panel;
        input.focus();
    }

    function fullscreenSaveActions(record) {
        const form = record.textarea.form;
        const actions = document.createElement('div');
        actions.className = 'z-tiptap-save-actions z-editor-fullscreen-actions';
        const close = document.createElement('button');
        close.type = 'button';
        close.className = 'btn btn-default';
        close.dataset.fullscreenClose = '';
        close.textContent = label('close');
        close.addEventListener('click', () => toggleFullscreen(record));
        actions.append(close);
        const controls = document.createElement('div');
        controls.className = 'z-editor-fullscreen-controls';
        actions.append(controls);
        const observers = [];
        for (const [id, key] of [['save_stay', 'save'], ['save_view', 'saveAndView']]) {
            const target = Array.from(form?.elements || []).find(el => el.id === id && el.type === 'submit');
            if (!target) continue;
            const button = document.createElement('button');
            button.type = 'button';
            button.className = id === 'save_stay' ? 'btn btn-primary' : 'btn btn-default';
            button.dataset.saveAction = id;
            button.textContent = label(key);
            button.title = label(key);
            const update = () => { button.disabled = target.matches(':disabled') || !record.editor.isEditable; };
            button.addEventListener('click', () => {
                update();
                if (!button.disabled && target.isConnected && target.form === form) {
                    selected(form).forEach(save);
                    target.click();
                }
            });
            const observer = new MutationObserver(update);
            observer.observe(target, { attributes: true, attributeFilter: ['disabled'] });
            record.editor.on('transaction', update);
            observers.push(() => { observer.disconnect(); record.editor.off('transaction', update); });
            update();
            controls.append(button);
        }
        const preview = form?.querySelector('[data-admin-preview="toggle"]');
        if (preview) {
            const toggle = preview.cloneNode(true);
            toggle.removeAttribute('id');
            toggle.type = 'button';
            controls.append(toggle);
        }
        if (actions.childElementCount) record.shell.prepend(actions);
        return () => {
            observers.forEach(dispose => dispose());
            actions.remove();
        };
    }

    function toggleFullscreen(record) {
        if (fullscreen) {
            const previous = fullscreen;
            previous.fullscreenCleanup?.();
            previous.shell.classList.remove('is-fullscreen');
            previous.toolbar.refresh?.();
            document.body.classList.remove('z-tiptap-fullscreen');
            fullscreen = null;
            if (live(previous)) previous.editor.view.focus();
            window.scrollTo(previous.scrollX, previous.scrollY);
            if (previous === record) return;
        }
        record.scrollX = window.scrollX;
        record.scrollY = window.scrollY;
        fullscreen = record;
        record.fullscreenCleanup = fullscreenSaveActions(record);
        record.shell.classList.add('is-fullscreen');
        record.toolbar.refresh?.();
        document.body.classList.add('z-tiptap-fullscreen');
        record.editor.view.focus();
    }

    function mount(textarea) {
        if (records.has(textarea) || !textarea.isConnected || !textarea.getClientRects().length) return;
        observer?.unobserve(textarea);
        pending.delete(textarea);
        let editor;
        const shell = document.createElement('div');
        shell.className = 'z-tiptap';
        try {
            const config = profile(textarea);
            textarea.id ||= `z-tiptap-${++sequence}`;
            const content = document.createElement('div');
            content.className = 'z-tiptap-content';
            shell.append(content);
            textarea.after(shell);
            const record = { textarea, shell, config, dirty: false, hidden: textarea.hidden, required: textarea.required };
            record.linkPolicy = window.z_editor_link_policy?.forField(textarea);
            record.linkHistory = record.linkPolicy?.history();
            const names = list => (list || []).flatMap(entry => typeof entry === 'object' ? names(entry.items) : [entry]);
            const searchEnabled = Boolean(config.menubar) || [config.toolbar, config.more, config.small?.toolbar, config.small?.more]
                .some(list => names(list).includes('search'));
            const extra = typeof config.extensions === 'function' ? config.extensions({ Editor, Extension, Node, Mark }) : config.extensions || [];
            editor = new Editor({
                element: content,
                injectCSS: false,
                extensions: [...extensions({ previewUrl: settings.mediaPreviewUrl, openProperties: mediaProperties,
                    mediaLabel: () => label('mediaProperties'), codeLanguages: config.codeLanguages, label,
                    openSearch: searchEnabled ? () => { openSearch(record, label); record.toolbar?.refresh?.(); } : null }),
                    ...(record.linkHistory ? [linkPolicyExtension(record.linkHistory)] : []), ...extra],
                content: importHTML(record.linkPolicy ? record.linkPolicy.prepare(textarea.value) : textarea.value),
                editable: !textarea.disabled && !textarea.readOnly,
                editorProps: {
                    handleDrop: (_view, event) => dropMedia(record, event),
                    handleDOMEvents: {
                        dragover: (_view, event) => {
                            if (!window.z_fileuploader?.filesIn(event)) return false;
                            window.z_fileuploader.clearDragState();
                            event.preventDefault(); event.stopPropagation(); return true;
                        }
                    },
                    attributes: {
                        id: `${textarea.id}-editor`,
                        class: 'z-tiptap-body', role: 'textbox', 'aria-multiline': 'true',
                        'aria-label': textarea.getAttribute('aria-label') || textarea.labels?.[0]?.textContent.trim() || textarea.name,
                        'aria-required': String(textarea.required),
                        lang: textarea.getAttribute('lang') || '', dir: textarea.getAttribute('dir') || 'auto'
                    },
                    transformPastedHTML: html => {
                        const cleaned = (config.transformPastedHTML || cleanPaste)(html);
                        return record.linkHistory ? record.linkHistory.prepare(cleaned) : cleaned;
                    }
                },
                onTransaction: ({ transaction, appendedTransactions }) => {
                    for (const tr of [transaction, ...appendedTransactions]) {
                        tr.steps.forEach(step => {
                            if (step instanceof LinkPolicyStep) record.linkHistory.apply(step.changes, step.reverse);
                        });
                    }
                },
                onUpdate: () => signal(record)
            });
            record.editor = editor;
            records.set(textarea, record);
            const actions = {
                link: () => editLink(record), zlink: () => selectLink(record),
                zmedia: () => selectMedia(record), fullscreen: () => toggleFullscreen(record),
                source: () => {
                    toggleSource(record, { exportHTML, label, load: html => load(record, html), signal: () => signal(record) });
                    record.toolbar.refresh?.();
                },
                tableProperties: () => tableProperties(record, label),
                cellProperties: () => cellProperties(record, label)
            };
            if (searchEnabled) actions.search = () => { openSearch(record, label); record.toolbar.refresh?.(); };
            record.toolbar = toolbar(record, actions, label);
            shell.prepend(record.toolbar);
            if (config.menubar) shell.prepend(menubar(record, actions, label));
            if (config.contextmenu) contextMenu(record, actions, label);
            textarea.hidden = true;
            textarea.dataset.tiptapInstalled = 'true';
            textarea.required = false;
            textarea.classList.remove('z_editor-init', 'tinymce-init');
            textarea.classList.add('z_editor', 'z_editor-installed');
            record.attributes = new MutationObserver(() => {
                editor.setEditable(!textarea.disabled && !textarea.readOnly, false);
                editor.view.dispatch(editor.state.tr);
            });
            record.attributes.observe(textarea, { attributes: true, attributeFilter: ['disabled', 'readonly'] });
            config.onCreate?.(editor, textarea);
        } catch (error) {
            const record = records.get(textarea);
            if (record) {
                record.attributes?.disconnect();
                textarea.hidden = record.hidden;
                textarea.required = record.required;
                delete textarea.dataset.tiptapInstalled;
                textarea.classList.remove('z_editor-installed');
            }
            editor?.destroy();
            records.delete(textarea);
            shell.remove();
            console.error('Could not initialize Zotonic Tiptap editor', error);
        }
    }

    function add(root) {
        for (const textarea of fields(root)) {
            if (records.has(textarea) || pending.has(textarea)) continue;
            pending.add(textarea);
            if (observer) observer.observe(textarea);
            else mount(textarea);
        }
        // Initialize fields already on screen synchronously, including newly shown tabs.
        for (const textarea of pending) {
            if (textarea.getClientRects().length) {
                const rect = textarea.getBoundingClientRect();
                if (rect.top < window.innerHeight + 200 && rect.bottom > -200) mount(textarea);
            }
        }
    }

    function removeRecord(record) {
        save(record);
        if (fullscreen === record) toggleFullscreen(record);
        if (linkRequest === record) linkRequest = null;
        if (mediaRequest === record) mediaRequest = null;
        if (propsRequest?.record === record) propsRequest = null;
        record.attributes.disconnect();
        record.editor.destroy();
        record.shell.remove();
        record.textarea.hidden = record.hidden;
        delete record.textarea.dataset.tiptapInstalled;
        record.textarea.required = record.required;
        record.textarea.classList.remove('z_editor-installed');
        records.delete(record.textarea);
    }

    const api = {
        init: () => add(document), add,
        save: root => selected(root).forEach(save),
        remove(root) {
            selected(root).forEach(removeRecord);
            for (const textarea of fields(root)) { observer?.unobserve(textarea); pending.delete(textarea); }
        },
        get: id => [...records.values()].find(record => record.textarea.id === id)?.editor,
        setContent(id, html) {
            const editor = api.get(id);
            if (!editor || !editor.isEditable) return false;
            return editor.commands.setContent(importHTML(html));
        },
        configure(options) {
            settings = { ...settings, ...options, labels: { ...settings.labels, ...options.labels } };
            // Admin widgets can initialize before the template's translated configuration.
            for (const { editor } of records.values()) editor.view.dispatch(editor.state.tr);
        },
        linkDone, mediaDone,
        Editor, Extension, Node, Mark
    };
    window.z_editor_tiptap = api;
    window.z_editor = api;
    document.addEventListener('submit', propertyForm, true);
    document.addEventListener('click', propertyForm, true);
    document.addEventListener('submit', event => {
        for (const record of selected(event.target)) {
            save(record);
            if (record.required && record.editor.isEditable && record.editor.isEmpty) {
                event.preventDefault(); event.stopImmediatePropagation();
                if (!record.shell.querySelector('.z-tiptap-error')) {
                    const message = document.createElement('div');
                    message.className = 'z-tiptap-error';
                    message.setAttribute('role', 'alert');
                    message.textContent = label('required');
                    record.shell.append(message);
                }
                record.editor.view.dom.setAttribute('aria-invalid', 'true');
                record.editor.commands.focus();
                return;
            }
        }
    }, true);
    document.addEventListener('reset', event => {
        const form = event.target;
        setTimeout(() => selected(form).forEach(record => {
            const html = record.linkPolicy ? record.linkPolicy.prepare(record.textarea.value) : record.textarea.value;
            record.editor.commands.setContent(importHTML(html), { emitUpdate: false });
            record.dirty = false;
        }), 0);
    });
    document.addEventListener('keydown', event => {
        if (event.key === 'Escape' && fullscreen && fullscreen.shell.contains(event.target)
            && !event.target.closest('.z-tiptap-link-panel') && !isMenuOpen()) {
            event.preventDefault(); event.stopPropagation(); toggleFullscreen(fullscreen);
        }
    }, true);
    document.addEventListener('click', event => {
        const labelElement = event.target.closest('label[for]');
        if (!labelElement) return;
        const record = records.get(document.getElementById(labelElement.htmlFor));
        if (record) { event.preventDefault(); record.editor.commands.focus(); }
    });
    // Clean up records after AJAX replacement, and discover textareas inserted by templates.
    new MutationObserver(mutations => {
        for (const record of records.values()) {
            if (!record.textarea.isConnected || !record.shell.isConnected) removeRecord(record);
        }
        for (const textarea of pending) {
            if (!textarea.isConnected) { observer?.unobserve(textarea); pending.delete(textarea); }
        }
        for (const mutation of mutations) for (const node of mutation.addedNodes) {
            if (node.nodeType === 1 && (node.matches(selector) || node.querySelector(selector))) add(node);
        }
    }).observe(document.documentElement, { childList: true, subtree: true });
}

if (!window.z_editor_tiptap) install();
