/* Contextual admin file drops. Transport remains in the fileuploader worker.
 * Dialog zones only populate the native input; their existing postback owns submission.
 */
(function() {
    'use strict';

    const selector = '[data-fileuploader], [data-fileuploader-input]';
    let highlighted;
    let dragDepth = 0;
    const pending = new Map();
    let uploaderBusy = false;
    let releaseTransportReload;
    const batches = new Map();
    let attempt = 0;
    let replacementDialogOpen = false;
    const message = key => document.getElementById('fileuploader-messages')?.dataset[key] || '';
    const uploadError = error => ['eacces', 'file_not_allowed'].includes(error) ? message('notAllowed')
        : error === 'file_too_large' ? message('tooLarge') : '';
    const containsFiles = event => Array.from(event.dataTransfer?.types || []).includes('Files');

    function reset() {
        highlighted?.classList.remove('is-dragover', 'dragover');
        highlighted = undefined;
        dragDepth = 0;
    }

    function zoneFor(target) {
        const zone = target.closest?.(selector);
        const modal = Array.from(document.querySelectorAll('.modal')).reverse().find(el => el.getClientRects().length);
        // A dialog owns the interaction, even when it has no upload field.
        if (document.getElementById('fileuploader-folder-dialog')?.open || !zone || (modal && !modal.contains(zone))) return null;
        return zone;
    }

    function report(zone, text, state = 'info') {
        const status = zone.querySelector('.fileuploader-status');
        if (status) {
            status.textContent = text;
            ['info', 'uploading', 'success', 'error'].forEach(value =>
                status.classList.toggle('is-' + value, value === state));
        } else if (state === 'error') {
            window.alert(text);
        }
    }

    function validationError(zone, files) {
        const input = zone.querySelector('input[type="file"]');
        const options = JSON.parse(zone.getAttribute('data-fileuploader') || '{}');
        const single = zone.hasAttribute('data-fileuploader-single') || options.is_medium
            || (zone.hasAttribute('data-fileuploader-input') && !input?.multiple);
        if (single && files.length !== 1) return message('single');
        const maxSize = Number(document.getElementById('fileuploader-messages')?.dataset.maxSize);
        const invalid = files.find(file => file.size === 0 || (maxSize > 0 && file.size > maxSize)
            || !accepts(file, input?.accept || zone.dataset.fileuploaderAccept));
        if (!invalid) return '';
        const key = invalid.size === 0 ? 'empty' : maxSize > 0 && invalid.size > maxSize ? 'oversized' : 'accept';
        return message(key).replace('{filename}', invalid.name)
            .replace('{size}', maxSize >= 1048576
                ? (maxSize / 1048576).toLocaleString(undefined, {maximumFractionDigits: 2}) + ' MB'
                : maxSize >= 1024 ? (maxSize / 1024).toLocaleString(undefined, {maximumFractionDigits: 2}) + ' KB'
                : maxSize + ' ' + message('bytes'));
    }

    function accepts(file, accept) {
        return !accept || accept.split(',').some(value => {
            const type = value.trim().toLowerCase();
            if (!type) return false;
            if (type.startsWith('.')) return file.name.toLowerCase().endsWith(type);
            // Missing browser MIME metadata is not evidence of an invalid file.
            if (!file.type) return true;
            return type.endsWith('/*') ? file.type.toLowerCase().startsWith(type.slice(0, -1))
                : file.type.toLowerCase() === type;
        });
    }

    function confirmReplacement(zone, defaults = {}) {
        if (replacementDialogOpen) return Promise.resolve(null);
        const template = document.getElementById('fileuploader-replace-template');
        if (!template) return Promise.resolve(null);
        replacementDialogOpen = true;
        return new Promise(resolve => {
            z_dialog_open({title: template.dataset.title, text: template.innerHTML,
                level: 'top', addclass: 'fileuploader-replace-dialog'});
            const dialog = document.querySelector('.fileuploader-replace-dialog');
            const update = dialog.querySelector('[name="media_metadata_update"]');
            const keepText = dialog.querySelector('[name="media_metadata_keep_text"]');
            const texts = dialog.querySelector('.media-replacement-texts');
            if (update && keepText && texts) {
                update.checked = defaults.media_metadata_update === true;
                keepText.checked = defaults.media_metadata_keep_text !== false;
                texts.hidden = !update.checked;
                update.addEventListener('change', () => { texts.hidden = !update.checked; });
            }
            $(dialog).one('hidden.bs.modal', () => {
                replacementDialogOpen = false;
                resolve(null);
            });
            dialog.querySelector('.fileuploader-replace-confirm').addEventListener('click', () => {
                resolve({media_metadata_update: update?.checked === true,
                    media_metadata_keep_text: keepText?.checked !== false});
                z_dialog_close('top');
            });
        });
    }

    async function selectFiles(zone, files, dropped) {
        if (zone.getAttribute('aria-busy') === 'true' || !files.length) return;
        const input = zone.querySelector('input[type="file"]');
        const options = JSON.parse(zone.getAttribute('data-fileuploader') || '{}');
        const error = validationError(zone, files);
        if (error) {
            zone.querySelector('.fileuploader-results')?.remove();
            zone.querySelector('.fileuploader-status')?.classList.toggle('has-results', false);
            report(zone, error, 'error');
            if (!dropped && input) input.value = '';
            return;
        }
        if (zone.hasAttribute('data-fileuploader-input')) {
            if (dropped) {
                const transfer = new DataTransfer();
                files.forEach(file => transfer.items.add(file));
                input.files = transfer.files;
                input.dispatchEvent(new Event('change', { bubbles: true }));
            }
            const form = input.form;
            if (form && batches.has(form.id)) {
                batches.delete(form.id);
                form.querySelector('.fileuploader-results')?.remove();
                form.querySelector('.fileuploader-status')?.classList.toggle('has-results', false);
            }
            report(zone, message('selected'));
            return;
        }
        if (zone.dataset.fileuploaderConfirm) {
            const replacement = await confirmReplacement(zone);
            if (!replacement) {
                if (input) input.value = '';
                return;
            }
            Object.assign(options, replacement);
        }
        if (!zone.id) zone.id = 'fileuploader-' + crypto.randomUUID();
        const batch = { zone, refresh: options.refresh, options: { ...options, refresh: false }, items: files.map(file => ({file, state: 'queued', percentage: 0})) };
        batches.set(zone.id, batch);
        renderBatch(batch);
        startBatch(batch);
    }

    async function selectFolders(zone, roots) {
        if (zone.getAttribute('aria-busy') === 'true') return;
        zone.setAttribute('aria-busy', 'true');
        try {
            const selection = await window.z_fileuploader_folders.review(roots, {message,
                validate: file => file.size === 0 ? message('folderEmpty').replace('{filename}', file.name) : validationError(zone, [file])});
            if (!selection) return;
            if (!zone.id) zone.id = 'fileuploader-' + crypto.randomUUID();
            const options = JSON.parse(zone.getAttribute('data-fileuploader') || '{}');
            const session = await window.z_fileuploader_folders.session(selection, options, importCall);
            if (!session) return;
            const directories = selection.records.filter(r => r.directory)
                .sort((a,b) => a.path.split('/').length - b.path.split('/').length);
            const files = selection.records.filter(r => !r.directory);
            const batch = {zone, refresh: !options.subject_id, folderImport: true, resume: session.resume,
                options: {...options, refresh: false, import_id: session.import_id,
                    nested: selection.nested, is_published: selection.is_published},
                collections: new Map(),
                items: [...(selection.nested ? directories : []), ...files].map(r =>
                    ({...r, file: r.file || {name: r.path}, percentage: 0}))};
            batches.set(zone.id, batch);
            renderBatch(batch);
            startBatch(batch);
        } catch (_) {
            report(zone, message('folderSessionFailed'), 'error');
        } finally {
            if (!pending.has(zone.id)) zone.removeAttribute('aria-busy');
        }
    }

    async function importCall(operation, data) {
        const response = await cotonic.broker.call('bridge/origin/model/fileuploader_import/post/' + operation,
            data, {timeout: 60000});
        if (response.payload.status !== 'ok') throw new Error(response.payload.error);
        return response.payload.result;
    }

    // Editor adapters reserve their own insertion positions, but share the batch lifecycle.
    window.z_fileuploader = {
        clearDragState: reset,
        isBusy: () => pending.size > 0 || uploaderBusy,
        editorUpload({zone, files, options, reserve}) {
            if (pending.has(zone.id) || !files.length) return false;
            const error = validationError(zone, files);
            if (error) { report(zone, error, 'error'); return false; }
            const insertion = reserve();
            if (!insertion) { report(zone, message('editorNoPosition'), 'error'); return false; }
            batches.get(zone.id)?.dispose?.();
            const batch = {zone, options, editor: true, ...insertion,
                items: files.map((file, index) => ({file, index, state: 'queued', percentage: 0}))};
            batches.set(zone.id, batch);
            renderBatch(batch);
            startBatch(batch);
            return true;
        }
    };

    function renderBatch(batch) {
        const status = batch.zone.querySelector('.fileuploader-status');
        if (!status) return;
        status.classList.toggle('has-results', true);
        batch.zone.querySelector('.fileuploader-results')?.remove();
        const results = document.createElement('div');
        results.className = 'fileuploader-results';
        const groups = new Map();
        if (batch.folderImport) {
            batch.overall = document.createElement('progress');
            batch.overall.max = batch.items.length;
            results.append(batch.overall);
        }
        batch.items.forEach(item => {
            const row = document.createElement('div');
            row.className = 'fileuploader-result';
            const name = document.createElement('strong');
            name.textContent = item.path || item.file.name;
            const state = document.createElement('span');
            state.className = 'fileuploader-result-state';
            const progress = document.createElement('progress');
            progress.max = 100;
            progress.setAttribute('aria-label', item.file.name);
            const feedback = document.createElement('div');
            feedback.className = 'fileuploader-result-feedback';
            const detail = document.createElement('span');
            feedback.append(progress, detail);
            row.append(state, name, feedback);
            if (batch.folderImport) {
                const folder = item.directory ? item.path : item.path.split('/').slice(0,-1).join('/');
                if (!groups.has(folder)) {
                    const group = document.createElement('details');
                    group.open = true;
                    const summary = document.createElement('summary');
                    summary.textContent = folder || '/';
                    group.append(summary);
                    results.append(group);
                    groups.set(folder, group);
                }
                groups.get(folder).append(row);
            } else results.append(row);
            Object.assign(item, {row, label: state, progress, detail});
        });
        const retry = document.createElement('button');
        retry.type = 'button';
        retry.className = 'btn btn-default';
        retry.textContent = message(batch.folderImport ? 'folderRetry' : 'retry');
        retry.hidden = true;
        retry.addEventListener('click', async () => {
            if (pending.has(batch.zone.id)) return;
            if (batch.form) {
                batch.form.requestSubmit();
                return;
            }
            if (batch.zone.dataset.fileuploaderConfirm) {
                const replacement = await confirmReplacement(batch.zone, batch.options);
                if (!replacement) return;
                Object.assign(batch.options, replacement);
            }
            batch.items.filter(item => item.state === 'failed' || (batch.folderImport && item.state === 'unattached')).forEach(item => {
                item.state = 'queued';
                item.error = '';
                item.percentage = 0;
            });
            startBatch(batch);
        });
        results.append(retry);
        const cancel = document.createElement('button');
        cancel.type = 'button';
        cancel.className = 'btn btn-default';
        cancel.textContent = message('cancel');
        cancel.addEventListener('click', () => {
            batch.items.filter(item => item.state === 'queued').forEach(item => item.state = 'cancelled');
            batch.cancelling = true;
            batch.hashController?.abort();
            if (batch.current.state === 'uploading') {
                batch.cancelling = true;
                cotonic.broker.publish('model/fileuploader/post/cancel', {target: batch.zone.id, upload_id: batch.attempt});
            }
            updateBatch(batch);
        });
        results.append(cancel);
        batch.cancel = cancel;
        if (batch.refresh) {
            const refresh = document.createElement('button');
            refresh.type = 'button';
            refresh.className = 'btn btn-primary';
            refresh.textContent = message('refresh');
            refresh.addEventListener('click', () => window.location.reload());
            results.append(refresh);
            batch.refreshButton = refresh;
        }
        status.after(results);
        batch.retry = retry;
    }

    function updateBatch(batch) {
        batch.items.forEach(item => {
            if (!item.label) return;
            const needsAction = ['unattached', 'notInserted'].includes(item.state);
            item.label.textContent = message(item.directory && item.state === 'saved' ? 'folderCreated'
                : item.state === 'uploading' ? 'transferring' : needsAction ? 'saved' : item.state);
            item.detail.textContent = item.error || (needsAction ? message(item.state)
                : item.state === 'uploading' ? item.percentage + '%' : '');
            item.row.dataset.state = item.state;
            item.progress.value = item.percentage;
            item.progress.hidden = !['queued', 'uploading', 'processing'].includes(item.state);
        });
        if (batch.cancel) batch.cancel.hidden = !pending.has(batch.zone.id) || batch.cancelling
            || !batch.items.some(item => ['queued', 'uploading'].includes(item.state));
        if (batch.retry) batch.retry.hidden = pending.has(batch.zone.id) || !batch.items.some(item => item.state === 'failed' || (batch.folderImport && item.state === 'unattached'));
        if (batch.overall) {
            const done = batch.items.filter(item => !['queued', 'uploading', 'processing'].includes(item.state)).length;
            batch.overall.value = done;
            batch.overall.setAttribute('aria-label', message('folderOverall').replace('{done}', done).replace('{total}', batch.items.length));
        }
        if (batch.refreshButton) batch.refreshButton.hidden = pending.has(batch.zone.id);
    }

    function startBatch(batch) {
        const {zone} = batch;
        batch.releaseReload = window.z_admin_edit_version?.holdReload?.();
        pending.set(zone.id, zone);
        zone.setAttribute('aria-busy', 'true');
        report(zone, message(batch.editor ? 'editorUploading' : 'uploading'), 'uploading');
        nextFile(batch);
    }

    async function nextFile(batch) {
        const {zone} = batch;
        const item = batch.items.find(item => item.state === 'queued');
        if (!item) {
            pending.delete(zone.id);
            zone.removeAttribute('aria-busy');
            const input = zone.querySelector('input[type="file"]');
            if (input) input.value = '';
            const failed = batch.items.some(item => ['failed', 'unattached', 'notInserted'].includes(item.state));
            const summary = message('summary')
                .replace('{saved}', batch.items.filter(item => ['saved', 'unattached', 'notInserted'].includes(item.state)).length)
                .replace('{total}', batch.items.length);
            const cancelled = batch.items.some(item => item.state === 'cancelled');
            report(zone, (batch.folderImport ? '' : summary + ' ') + message(failed ? 'processingFailure' : cancelled ? 'cancelledSummary' : batch.editor ? 'editorFinished' : batch.folderImport ? 'folderFinished' : 'finished'), failed ? 'error' : cancelled ? 'info' : 'success');
            // Release successful File objects; retries retain only failed files.
            batch.items.filter(item => item.state !== 'failed').forEach(item => item.file = {name: item.file.name});
            if (!batch.items.some(item => item.state === 'failed')) batch.dispose?.();
            updateBatch(batch);
            batch.releaseReload?.();
            return;
        }
        batch.cancelling = false;
        batch.current = item;
        batch.attempt = String(++attempt);
        item.state = 'uploading';
        updateBatch(batch);
        try {
            await cotonic.ready;
            if (batch.cancelling) {
                batch.current.state = 'cancelled';
                nextFile(batch);
                return;
            }
            const data = {...batch.options};
            if (batch.folderImport) {
                data.relative_path = item.path;
                if (item.directory) {
                    item.state = 'processing';
                    updateBatch(batch);
                    const collection = await importCall('collection', data);
                    batch.collections.set(item.path, collection.id);
                    if (!item.link) {
                        const link = document.createElement('a');
                        link.href = collection.url;
                        link.textContent = item.path;
                        item.row.querySelector('strong').replaceWith(link);
                        item.link = link;
                    }
                    finish(zone.id, false, batch.attempt);
                    return;
                }
                if (!item.mediaId && (batch.resume || item.tried)) {
                    item.state = 'processing';
                    updateBatch(batch);
                    batch.hashController = new AbortController();
                    const digest = await window.z_fileuploader_folders.hash(item.file, batch.hashController.signal);
                    batch.hashController = undefined;
                    if (batch.cancelling) {
                        item.state = 'cancelled';
                        nextFile(batch);
                        return;
                    }
                    const reuse = await importCall('reuse', {...data, digest});
                    item.mediaId = reuse.id;
                }
                if (batch.cancelling) {
                    item.state = 'cancelled';
                    nextFile(batch);
                    return;
                }
                item.tried = true;
                if (item.mediaId) {
                    item.state = 'processing';
                    updateBatch(batch);
                    await importCall('link', data);
                    finish(zone.id, false, batch.attempt, true, undefined, item.mediaId);
                    return;
                }
                const parent = item.path.split('/').slice(0,-1).join('/');
                if (data.nested && parent) {
                    const id = batch.collections.get(parent);
                    if (!id) throw new Error('missing_parent');
                    data.subject_id = id;
                    data.predicate = 'haspart';
                }
            }
            item.state = 'uploading';
            updateBatch(batch);
            cotonic.broker.publish('model/fileuploader/post/new', {
                files: [{name: '0000000000', file: item.file}],
                ready_topic: 'bridge/origin/zotonic-transport/mod_fileuploader',
                ready_msg: {cmd: 'drop', target: zone.id, upload_id: batch.attempt, data},
                progress_topic: 'model/fileuploader/event/admin-progress',
                progress_msg: {target: zone.id, upload_id: batch.attempt},
                failure_topic: 'model/fileuploader/event/admin-failure',
                failure_msg: {target: zone.id, upload_id: batch.attempt}
            });
        } catch (error) {
            batch.hashController = undefined;
            if (error.name === 'AbortError') {
                item.state = 'cancelled';
                nextFile(batch);
            } else {
                finish(zone.id, true, batch.attempt, false, error.message);
            }
        }
    }

    function finish(target, failed, uploadId, saved = false, error, mediaId) {
        const batch = batches.get(target);
        if (!pending.has(target) || !batch || (uploadId && uploadId !== batch.attempt)) return;
        batch.current.mediaId = mediaId || batch.current.mediaId;
        batch.current.error = batch.folderImport && failed
            ? message(error === 'file_changed' ? 'folderFileChanged' : error === 'hash_failed' ? 'folderHashFailed' : batch.current.directory ? 'folderFailed' : batch.current.mediaId ? 'folderLinkFailed' : 'failure') : uploadError(error);
        batch.current.state = failed ? (saved || batch.current.mediaId ? 'unattached' : 'failed') : 'saved';
        if (!failed && batch.editor) {
            try {
                if (!Number.isSafeInteger(mediaId) || !batch.insert(mediaId, batch.current.index)) batch.current.state = 'notInserted';
            } catch (_) { batch.current.state = 'notInserted'; }
        }
        batch.current.percentage = failed ? batch.current.percentage : 100;
        nextFile(batch);
        if (!failed && batch.options?.is_medium && batch.options.media_metadata_update) {
            // Finish upload feedback and release navigation guards before reloading.
            setTimeout(() => window.z_admin_edit_version?.expectChange(batch.options.id), 0);
        }
    }

    function startDialog({target, upload_id: uploadId, files}) {
        if (pending.has(target)) return;
        const form = document.getElementById(target);
        if (!form?.hasAttribute('data-fileuploader-feedback')) return;
        const zone = form.closest('[data-fileuploader-input]');
        const items = files.map(({file}) => ({file, state: 'uploading', percentage: 0}));
        if (!items.length) return;
        const batch = {zone: form, form, inputZone: zone, items, current: items[0], attempt: uploadId};
        batch.releaseReload = window.z_admin_edit_version?.holdReload?.();
        batches.set(target, batch);
        pending.set(target, form);
        form.setAttribute('aria-busy', 'true');
        zone?.setAttribute('aria-busy', 'true');
        // Form values have already been serialized by the existing transport.
        // Keep fieldsets enabled so the newly rendered Cancel button remains usable.
        batch.controls = Array.from(form.elements).filter(el => el.tagName !== 'FIELDSET' && !el.disabled);
        batch.controls.forEach(el => el.disabled = true);
        z_unmask(target);
        renderBatch(batch);
        report(form, message('uploading'), 'uploading');
        updateBatch(batch);
    }

    function finishDialog({target, upload_id: uploadId, failed, error, cancelled}) {
        const batch = batches.get(target);
        if (!batch?.form || !pending.has(target) || uploadId !== batch.attempt) return;
        pending.delete(target);
        batch.form.removeAttribute('aria-busy');
        batch.inputZone?.removeAttribute('aria-busy');
        batch.controls.forEach(el => el.disabled = false);
        z_unmask(target);
        batch.current.state = cancelled ? 'cancelled' : failed ? 'failed' : 'saved';
        if (!failed) batch.current.percentage = 100;
        report(batch.form, cancelled ? message('cancelledSummary') : failed ? (uploadError(error) || error || message('failure')) : message('finished'), cancelled ? 'info' : failed ? 'error' : 'success');
        updateBatch(batch);
        // Success keeps the normal close/redirect actions; retain failed inputs for retry.
        if (!failed) batches.delete(target);
        batch.releaseReload?.();
    }

    cotonic.ready.then(() => {
        cotonic.broker.subscribe('model/fileuploader/event/cancelled', ({payload}) => {
            const batch = batches.get(payload.target);
            if (!batch || !pending.has(payload.target) || payload.upload_id !== batch.attempt) return;
            batch.cancelling = false;
            if (!payload.cancelled) {
                batch.current.state = 'processing';
                updateBatch(batch);
            } else if (batch.form) {
                finishDialog({...payload, cancelled: true});
            } else {
                batch.current.state = 'cancelled';
                nextFile(batch);
            }
        });
        cotonic.broker.subscribe('model/fileuploader/event/dialog-start', msg => startDialog(msg.payload));
        cotonic.broker.subscribe('model/fileuploader/event/dialog-failure', msg => finishDialog({...msg.payload, failed: true}));
        cotonic.broker.subscribe('model/fileuploader/event/dialog-complete', msg => finishDialog(msg.payload));
        cotonic.broker.subscribe('model/fileuploader/event/admin-progress', ({payload}) => {
            const batch = batches.get(payload.target);
            if (!batch || !pending.has(payload.target) || payload.upload_id !== batch.attempt) return;
            batch.current.percentage = Math.max(0, Math.min(100, Number(payload.percentage) || 0));
            batch.current.state = batch.current.percentage === 100 ? 'processing' : 'uploading';
            updateBatch(batch);
        });
        cotonic.broker.subscribe('model/fileuploader/event/busy', msg => {
            uploaderBusy = msg.payload;
            if (uploaderBusy && !releaseTransportReload) {
                releaseTransportReload = window.z_admin_edit_version?.holdReload?.();
            } else if (!uploaderBusy) {
                releaseTransportReload?.();
                releaseTransportReload = undefined;
            }
        });
        cotonic.broker.subscribe('model/fileuploader/event/admin-failure', msg => finish(msg.payload.target, true, msg.payload.upload_id, false, msg.payload.error));
        cotonic.broker.subscribe('model/fileuploader/event/admin-complete', msg => finish(msg.payload.target, msg.payload.failed, msg.payload.upload_id, msg.payload.saved, undefined, msg.payload.media_id));
    });

    // Keep direct uploads protected through server-side processing as well.
    // The worker also covers uploads submitted by the shared upload dialog.
    window.addEventListener('beforeunload', event => {
        if (pending.size || uploaderBusy) {
            event.preventDefault();
            event.returnValue = '';
        }
    });

    document.addEventListener('submit', event => {
        if (pending.has(event.target.id)) {
            event.preventDefault();
            event.stopImmediatePropagation();
        } else if (event.target.hasAttribute?.('data-fileuploader-feedback')) {
            const zone = event.target.closest('[data-fileuploader-input]');
            const input = zone?.querySelector('input[type="file"]');
            if (input?.files.length) {
                const error = validationError(zone, Array.from(input.files));
                if (error) {
                    event.preventDefault();
                    event.stopImmediatePropagation();
                    report(zone, error, 'error');
                }
            }
        }
    }, true);

    document.addEventListener('change', event => {
        if (!event.target.matches('input[type="file"]')) return;
        const zone = zoneFor(event.target);
        if (event.target.hasAttribute('data-fileuploader-folder-picker') && zone?.hasAttribute('data-fileuploader-folders')) {
            event.stopPropagation();
            try { selectFolders(zone, window.z_fileuploader_folders.fromFiles(Array.from(event.target.files))); }
            catch (_) { report(zone, message('folderPath'), 'error'); }
            event.target.value = '';
            return;
        }
        if (zone && zone !== document.body) {
            // Independent uploads must not dirty or submit the surrounding edit form.
            if (!zone.hasAttribute('data-fileuploader-input')) event.stopPropagation();
            selectFiles(zone, Array.from(event.target.files), false);
        }
    }, true);
    document.addEventListener('dragenter', event => {
        if (containsFiles(event)) dragDepth++;
    });
    document.addEventListener('dragover', event => {
        if (!containsFiles(event) || event.defaultPrevented) return;
        event.preventDefault(); // Never navigate away when files miss a zone.
        const zone = zoneFor(event.target);
        highlighted?.classList.remove('is-dragover', 'dragover');
        highlighted = zone;
        zone?.classList.add('is-dragover');
        if (zone === document.body) zone.classList.add('dragover');
        event.dataTransfer.dropEffect = zone && zone.getAttribute('aria-busy') !== 'true' ? 'copy' : 'none';
    });
    document.addEventListener('dragleave', event => {
        if (containsFiles(event) && --dragDepth <= 0) reset();
    });
    document.addEventListener('drop', event => {
        if (!containsFiles(event) || event.defaultPrevented) return;
        event.preventDefault();
        const zone = zoneFor(event.target);
        reset();
        if (!zone) return;
        const items = Array.from(event.dataTransfer.items || []).filter(item => item.kind === 'file');
        const entries = items.map(item => item.webkitGetAsEntry?.());
        if (entries.some(entry => entry?.isDirectory)) {
            if (zone.hasAttribute('data-fileuploader-folders') && entries.every(Boolean)) {
                selectFolders(zone, entries);
                return;
            }
            report(zone, message('folder'), 'error');
            return;
        }
        selectFiles(zone, Array.from(event.dataTransfer.files), true);
    });
    window.addEventListener('blur', reset);
    document.addEventListener('dragend', reset);
})();
