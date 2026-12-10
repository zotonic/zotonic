/* Copyright 2026 Zotonic. Apache-2.0. */
(function () {
    "use strict";
    if (window.z_authentication_terms) return;
    window.z_authentication_terms = true;

    let userId, generation = 0, checking = false, queued = false;
    let dialog, revision, saving = false;
    const call = async (path, payload = {}) => {
        const response = await cotonic.broker.call(
            'bridge/origin/model/authentication_terms/' + path, payload, { timeout: 15000 });
        if (response.payload.status !== 'ok') throw response.payload.error;
        return response.payload.result;
    };
    const close = () => {
        if (dialog?.[0].isConnected) {
            window.jQuery.dialogClose({ level: Number(dialog.attr('data-modal-level')) });
        }
        dialog = undefined;
        revision = undefined;
    };
    const show = result => {
        if (dialog?.[0].isConnected && revision === result.revision) return;
        close();
        // Title is a translation, escaped before passing to the dialog's HTML API.
        const title = document.createElement('span');
        title.textContent = result.title;
        dialog = window.jQuery.dialogAdd({ title: title.innerHTML, text: result.html,
            backdrop: 'static', keyboard: false, level: 'top' });
        if (!dialog) return;
        revision = result.revision;
        const form = dialog[0].querySelector('[data-terms-agreement]');
        const error = form.querySelector('[data-terms-error]');
        form.querySelector('[data-terms-logoff]').addEventListener('click', () => {
            cotonic.broker.publish('model/auth/post/logoff', {});
        });
        form.addEventListener('submit', async event => {
            event.preventDefault();
            if (saving || !form.reportValidity()) return;
            const started = generation;
            saving = true;
            error.hidden = true;
            const button = form.querySelector('[type=submit]');
            button.disabled = true;
            try {
                await call('post/accept', { token: form.dataset.token, agree: form.elements.agree.checked });
                if (started === generation) close();
            } catch (reason) {
                if (started === generation) {
                    if (reason === 'terms_changed' || reason === 'disabled') close();
                    else error.hidden = false;
                }
            } finally {
                saving = false;
                button.disabled = false;
                check();
            }
        });
    };
    async function check() {
        if (!Number.isInteger(userId)) return;
        if (checking || saving) { queued = true; return; }
        checking = true;
        queued = false;
        const started = generation;
        try {
            const result = await call('get/prompt');
            if (started !== generation || result.user_id !== userId) return;
            if (result.required) show(result);
            else close();
        } catch (_) {
            // Retry on the next auth check/reconnection; never infer acceptance.
        } finally {
            checking = false;
            if (queued) check();
        }
    }
    cotonic.ready.then(() => {
        cotonic.broker.subscribe('model/auth/event/auth', message => {
            const next = message.payload.is_authenticated ? message.payload.user_id : undefined;
            if (next !== userId) {
                generation++;
                userId = next;
                close();
            }
            check();
        });
        cotonic.broker.subscribe('bridge/origin/status', message => {
            if (message.payload.is_connected) check();
        });
    });
})();
