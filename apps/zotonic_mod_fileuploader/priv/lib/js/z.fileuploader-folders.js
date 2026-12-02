/* Folder discovery is separate from transport. Retain entries synchronously during drop;
 * readEntries may return several pages. Paths are metadata, never filesystem destinations. */
(function() {
    'use strict';
    const limits = {entries: 10000, depth: 32};
    const housekeeping = ({name, isDirectory}) => {
        const lower = name.toLowerCase();
        if (name.startsWith('.') || name === '__MACOSX') return true;
        if (isDirectory) return lower === '$recycle.bin';
        return name.startsWith('~$') || lower.endsWith('.crdownload')
            || ['thumbs.db', 'thumbs.db:encryptable', 'ehthumbs.db', 'ehthumbs_vista.db', 'desktop.ini'].includes(lower);
    };
    const validPath = path => typeof path === 'string' && new TextEncoder().encode(path).length <= 4096
        && path.split('/').length <= limits.depth && path.split('/').every(p => p && p !== '.' && p !== '..'
            && new TextEncoder().encode(p).length <= 255 && !/[\\\x00-\x1f\x7f]/.test(p));
    const read = (start, signal) => new Promise((resolve, reject) => {
        const cancel = () => reject(new DOMException('Cancelled', 'AbortError'));
        if (signal.aborted) return cancel();
        signal.addEventListener('abort', cancel, {once: true});
        const done = callback => value => { signal.removeEventListener('abort', cancel); callback(value); };
        try { start(done(resolve), done(reject)); }
        catch (error) { done(reject)(error); }
    });

    async function discover(roots, {signal, message, onProgress = () => {}}) {
        const records = [];
        const seen = new Set();
        let count = 0;
        const check = () => { if (signal.aborted) throw new DOMException('Cancelled', 'AbortError'); };
        async function visit(entry, parent = '') {
            check();
            if (++count > limits.entries) throw new Error(message('folderLimit'));
            const path = parent ? parent + '/' + entry.name : entry.name;
            if (!validPath(path)) throw new Error(message('folderPath'));
            if (seen.has(path)) throw new Error(message('folderDuplicate'));
            seen.add(path);
            if (housekeeping(entry)) {
                records.push({path, state: 'skipped', error: message('folderHousekeeping')});
            } else if (entry.isDirectory) {
                records.push({path, directory: true, state: 'queued', percentage: 0});
                try {
                    const reader = entry.createReader();
                    for (;;) {
                        check();
                        const page = await read((ok, fail) => reader.readEntries(ok, fail), signal);
                        if (!page.length) break;
                        for (const child of page) await visit(child, path);
                    }
                } catch (e) {
                    if (e.name === 'AbortError' || count > limits.entries || e.message === message('folderPath') || e.message === message('folderDuplicate')) throw e;
                    records.push({path, state: 'skipped', error: message('folderUnreadable')});
                }
            } else {
                try { records.push({path, file: await read((ok, fail) => entry.file(ok, fail), signal), state: 'queued', percentage: 0}); }
                catch (e) { if (e.name === 'AbortError') throw e; records.push({path, state: 'skipped', error: message('folderUnreadable')}); }
            }
            check();
            onProgress(records);
        }
        for (const root of roots) await visit(root);
        return records;
    }

    async function review(roots, {message, validate}) {
        const dialog = document.getElementById('fileuploader-folder-dialog');
        if (!dialog || dialog.open) return null;
        const controller = new AbortController();
        const status = dialog.querySelector('[role="status"]');
        const details = dialog.querySelector('.fileuploader-folder-entries');
        const upload = dialog.querySelector('[value="upload"]');
        const nested = dialog.querySelector('[name="nested"]');
        const published = dialog.querySelector('[name="published"]');
        upload.disabled = true;
        nested.checked = false;
        details.replaceChildren();
        status.textContent = message('folderReading');
        dialog.returnValue = '';
        dialog.showModal();
        const closed = new Promise(resolve => dialog.addEventListener('close', () => {
            controller.abort();
            resolve(dialog.returnValue === 'upload');
        }, {once: true}));
        try {
            const records = await discover(roots, {signal: controller.signal, message});
            for (const record of records) {
                if (record.file) {
                    const error = validate(record.file);
                    if (error) Object.assign(record, {state: 'skipped', error});
                }
            }
            const files = records.filter(r => r.file && r.state === 'queued');
            const folders = records.filter(r => r.directory);
            const bytes = files.reduce((n, r) => n + r.file.size, 0);
            const size = bytes < 1048576 ? bytes.toLocaleString() + ' B'
                : (bytes / 1048576).toLocaleString(undefined, {maximumFractionDigits: 2}) + ' MB';
            status.textContent = message('folderSummary').replace('{files}', files.length)
                .replace('{folders}', folders.length).replace('{size}', size)
                .replace('{skipped}', records.filter(r => r.state === 'skipped').length);
            for (const r of records) {
                const li = document.createElement('li');
                li.textContent = r.path + (r.directory ? '/' : '') + (r.error ? ' — ' + r.error : '');
                details.append(li);
            }
            const enable = () => upload.disabled = !files.length && !(nested.checked && folders.length);
            nested.onchange = enable;
            enable();
            if (!await closed) return null;
            return {records, nested: nested.checked, is_published: published.checked};
        } catch (error) {
            if (error.name !== 'AbortError') status.textContent = error.message || message('folderUnreadable');
            await closed;
            return null;
        }
    }
    function manifest(records, nested) {
        return records.filter(r => r.state === 'queued' && (nested || !r.directory)).map(r => ({
            path: r.path, directory: r.directory === true,
            size: r.file?.size || 0, modified: r.file?.lastModified || 0
        }));
    }

    async function session(selection, options, call) {
        const data = {...options, nested: selection.nested, is_published: selection.is_published,
            entries: manifest(selection.records, selection.nested)};
        const candidates = await call('candidates', data);
        if (candidates.length) {
            const dialog = document.getElementById('fileuploader-resume-dialog');
            if (!dialog || dialog.open) return null;
            dialog.returnValue = '';
            dialog.querySelector('[data-import-complete]').hidden = !candidates[0].is_complete;
            dialog.showModal();
            const choice = await new Promise(resolve => dialog.addEventListener('close',
                () => resolve(dialog.returnValue), {once: true}));
            if (choice === 'resume') return {import_id: candidates[0].import_id, resume: true};
            if (choice !== 'new') return null;
        }
        return {...await call('session', data), resume: false};
    }

    // Hash in a worker to keep memory bounded and the admin responsive for large files.
    function hash(file, signal) {
        return new Promise((resolve, reject) => {
            const worker = new Worker('/lib/js/z.media-upload-hash.js');
            const done = (error, digest) => {
                worker.terminate();
                signal.removeEventListener('abort', cancel);
                if (error) reject(error); else resolve(digest);
            };
            const cancel = () => done(new DOMException('Cancelled', 'AbortError'));
            signal.addEventListener('abort', cancel, {once: true});
            if (signal.aborted) return cancel();
            worker.onmessage = ({data}) => typeof data.digest === 'string'
                ? done(null, data.digest) : done(new Error('hash_failed'));
            worker.onerror = () => done(new Error('hash_failed'));
            worker.postMessage({type: 'media-upload-hash', file});
        });
    }

    // A directory picker exposes relative paths but does not expose empty directories.
    function fromFiles(files) {
        const root = {children: new Map()};
        for (const file of files) {
            const path = file.webkitRelativePath;
            if (!validPath(path)) throw new Error('invalid_path');
            const parts = path.split('/');
            let parent = root;
            parts.forEach((name, i) => {
                if (i === parts.length - 1) {
                    if (parent.children.has(name)) throw new Error('duplicate_path');
                    parent.children.set(name, {name, isDirectory: false, file: ok => ok(file)});
                } else {
                    if (!parent.children.has(name)) {
                        const node = {name, isDirectory: true, children: new Map()};
                        node.createReader = () => {
                            let sent = false;
                            return {readEntries: ok => { const entries = sent ? [] : [...node.children.values()]; sent = true; ok(entries); }};
                        };
                        parent.children.set(name, node);
                    }
                    parent = parent.children.get(name);
                    if (!parent.isDirectory) throw new Error('duplicate_path');
                }
            });
        }
        return [...root.children.values()];
    }
    window.z_fileuploader_folders = {discover, review, validPath, fromFiles, manifest, session, hash};
})();
