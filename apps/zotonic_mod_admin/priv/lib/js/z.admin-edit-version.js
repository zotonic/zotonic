/* Copyright 2026 Zotonic. Apache-2.0. */
(function () {
    "use strict";
    if (window.z_admin_edit_version) return;
    const forms = new Map();
    let sequence = 0;
    let reloadHolds = 0;

    const escapeText = text => {
        const span = document.createElement('span');
        span.textContent = text || '';
        return span.innerHTML;
    };
    const connected = () => Array.from(forms.values()).filter(state => state.form.isConnected);
    function clearExpectation(state) {
        clearTimeout(state.expected?.timer);
        state.expected = undefined;
    }
    function reloadPage(state, mode = 'auto') {
        const button = state.form.querySelector('[data-edit-version-reload]');
        const dirty = connected().some(item => item.dirty);
        if (dirty || mode === 'dialog') {
            window.z_dialog_confirm({
                title: escapeText(button.dataset.title),
                text: escapeText(dirty ? button.dataset.confirm : button.dataset.changed),
                ok: escapeText(button.textContent),
                cancel: escapeText(button.dataset.cancel),
                on_confirm: () => window.location.reload()
            });
        } else window.location.reload();
    }
    function expectedChange() {
        const states = connected();
        // An acknowledgement may make a queued reload unnecessary.
        states.filter(state => state.expected?.confirmed && !state.changed())
            .forEach(clearExpectation);
        const ready = states.filter(state => state.expected && state.changed());
        // Confirmed changes stay queued while uploads or form saves finish.
        ready.forEach(state => {
            state.expected.confirmed = true;
            clearTimeout(state.expected.timer);
        });
        if (reloadHolds || states.some(state => state.pending) || !ready.length) return;
        const mode = ready.some(state => state.expected.mode === 'dialog') ? 'dialog' : 'auto';
        // Consume once, including cancellation or closing the reload dialog.
        states.forEach(clearExpectation);
        reloadPage(ready[0], mode);
    }

    function watch(formId, id) {
        const form = document.getElementById(formId);
        if (!form || forms.get(formId)?.form === form) return;
        forms.get(formId)?.dispose();
        // Overview pages use a container instead of a submit form.
        const input = form.querySelector('input[name="z_edit_version"]');
        if (!input) return;
        const warning = form.querySelector('[data-edit-version-warning]');
        const state = { form, id, observed: Number(input.value), pending: false, dirty: false };
        const options = { wid: 'admin-edit-version-' + (++sequence) };
        const topics = ['bridge/origin/model/rsc/event/' + id + '/update',
            'bridge/origin/model/media/event/' + id + '/+', 'bridge/origin/status',
            'model/admin/event/media-version'];
        let poll, timeout, dismissedVersion = 0;
        let editRevision = 0, submittedRevision = 0;
        state.changed = () => state.observed > Number(input.value);
        const show = () => {
            if (warning) warning.hidden = state.pending || !state.changed()
                || state.observed <= dismissedVersion;
            expectedChange();
        };
        state.show = show;
        const check = expectation => {
            if (!form.isConnected) { state.dispose(); return; }
            const baseline = Number(input.value);
            cotonic.broker.call('bridge/origin/model/rsc/get/' + id + '/version', {}, { timeout: 10000 })
                .then(msg => {
                    // Discard a read started before our own save acknowledgement.
                    if (!form.isConnected) return;
                    if (baseline !== Number(input.value)) {
                        if (expectation && state.expected === expectation) check(expectation);
                        return;
                    }
                    if (msg.payload.status === 'ok' && Number.isInteger(msg.payload.result)) {
                        state.observed = Math.max(state.observed, msg.payload.result);
                        show();
                        // A completed operation that did not change the displayed
                        // properties must not arm a reload for a later unrelated edit.
                        if (expectation && state.expected === expectation && !state.changed()) {
                            clearExpectation(state);
                        }
                    }
                }).catch(() => { /* Server-side version checks also protect offline forms. */ });
        };
        const updated = msg => {
            const version = msg.payload?.version;
            // Media processing and menu saves do not change the fields being edited.
            // Never skip a missing version: it could contain somebody else's edit.
            if (msg.topic === topics[0] && ['media_processing', 'menu'].includes(msg.payload?.reason)
                && msg.payload.id === id && Number.isInteger(version)
                && msg.payload.previous_version === Number(input.value)
                && version === msg.payload.previous_version + 1) {
                input.value = String(version);
            }
            if (msg.topic === 'model/admin/event/media-version') {
                // A media replacement leaves the form's unsaved text intact.
                if (form.tagName === 'FORM' && !form.hasAttribute('data-translation-edit-form')
                    && msg.payload.id === id && Number.isInteger(version)
                    && msg.payload.previous_version === Number(input.value)
                    && version > msg.payload.previous_version) {
                    input.value = String(version);
                    state.observed = Math.max(state.observed, version);
                    show();
                }
                return;
            }
            if (Number.isInteger(version)) {
                state.observed = Math.max(state.observed, version);
                show();
            } else check();
        };
        const dirty = () => { editRevision++; state.dirty = true; };
        const submit = () => {
            window.jQuery?.(form).data('ui-formdirty')?.checkMutations();
            submittedRevision = editRevision;
            state.pending = true;
            show();
            clearTimeout(timeout);
            timeout = setTimeout(() => { state.pending = false; show(); check(); }, 30000);
        };
        state.finish = version => {
            window.jQuery?.(form).data('ui-formdirty')?.checkMutations();
            clearTimeout(timeout);
            state.pending = false;
            if (Number.isInteger(version)) {
                input.value = String(version);
                state.dirty = editRevision !== submittedRevision;
                form.dispatchEvent(new CustomEvent('z:formSaved', { bubbles: true }));
            }
            show();
            check();
        };
        const reload = () => reloadPage(state);
        state.expectChange = mode => {
            clearExpectation(state);
            const expectation = {mode};
            expectation.timer = setTimeout(() => {
                if (state.expected === expectation) clearExpectation(state);
            }, 30000);
            state.expected = expectation;
            check(expectation);
        };
        const dismiss = () => {
            dismissedVersion = state.observed;
            show();
        };
        form.addEventListener('input', dirty);
        form.addEventListener('change', dirty);
        form.addEventListener('z:editorChange', dirty);
        window.jQuery?.(form).on('z:editorChange.adminEditVersion', dirty);
        window.jQuery?.(form).on('z:formSubmit.adminEditVersion', submit);
        form.addEventListener('submit', submit, true);
        form.querySelector('[data-edit-version-reload]')?.addEventListener('click', reload);
        form.querySelector('[data-edit-version-dismiss]')?.addEventListener('click', dismiss);
        window.addEventListener('focus', check);
        state.dispose = () => {
            clearExpectation(state);
            clearInterval(poll);
            clearTimeout(timeout);
            cotonic.broker.unsubscribe(topics, options);
            window.removeEventListener('focus', check);
            form.removeEventListener('input', dirty);
            form.removeEventListener('change', dirty);
            form.removeEventListener('z:editorChange', dirty);
            window.jQuery?.(form).off('.adminEditVersion');
            form.removeEventListener('submit', submit, true);
            form.querySelector('[data-edit-version-reload]')?.removeEventListener('click', reload);
            form.querySelector('[data-edit-version-dismiss]')?.removeEventListener('click', dismiss);
            if (forms.get(formId) === state) forms.delete(formId);
        };
        forms.set(formId, state);
        cotonic.broker.subscribe(topics, updated, options);
        poll = setInterval(check, 15000);
        check();
    }

    window.z_admin_edit_version = {
        watch,
        // Hold automatic navigation during an operation; release in every
        // success, failure and cancellation path. Releases are idempotent.
        holdReload() {
            reloadHolds++;
            let released = false;
            return () => {
                if (released) return;
                released = true;
                reloadHolds--;
                expectedChange();
            };
        },
        // Call after a server routine has committed successfully. Existing or
        // delayed notifications and a fresh version read share the same path.
        // mode "auto" reloads clean pages; "dialog" always asks first. Dirty
        // forms always get a dialog. No change, read failure/expiry, or missing
        // watchers never forces navigation or acknowledges a save baseline.
        expectChange(id, {mode = 'auto'} = {}) {
            const resourceId = Number(id);
            connected().filter(state => state.id === resourceId)
                .forEach(state => state.expectChange(mode === 'dialog' ? 'dialog' : 'auto'));
            expectedChange();
        },
        saved(formId, id, version) {
            const state = forms.get(formId);
            if (state?.id === id && state.pending && state.form.isConnected) state.finish(version);
        },
        savedOverview(id, expectedVersion, version) {
            const expected = Number(expectedVersion);
            if (!Number.isInteger(expected) || !Number.isInteger(version) || version < expected) return;
            for (const state of forms.values()) {
                // A fresh dialog can save while its parent overview is already stale.
                // Only acknowledge saves based on the version displayed by this overview.
                if (state.id === id && state.form.isConnected
                    && state.form.hasAttribute('data-edit-version-overview')
                    && Number(state.form.querySelector('input[name="z_edit_version"]').value) === expected) {
                    state.finish(version);
                }
            }
        }
    };
})();
