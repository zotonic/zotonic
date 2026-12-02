const {test} = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
const context = {window: {}, TextEncoder, DOMException};
vm.runInNewContext(fs.readFileSync('apps/zotonic_mod_fileuploader/priv/lib/js/z.fileuploader-folders.js', 'utf8'), context);
const {discover, validPath, fromFiles} = context.window.z_fileuploader_folders;
const file = name => ({name, isDirectory: false, file: ok => ok({name, size: 10})});
const directory = (name, pages) => ({name, isDirectory: true, createReader() {let n = 0; return {readEntries: ok => ok(pages[n++] || [])};}});
const options = () => ({signal: new AbortController().signal, message: key => key});
test('reads every directory page, retains empty folders and distinct relative paths', async () => {
    const entries = await discover([directory('root', [Array.from({length: 100}, (_,i) => file('f'+i)), [directory('empty', []), directory('sub', [[file('f0')]])]])], options());
    assert.equal(entries.filter(r => r.file).length, 101);
    assert(entries.some(r => r.path === 'root/empty' && r.directory));
    assert(entries.some(r => r.path === 'root/sub/f0'));
});
test('housekeeping and unreadable entries are reported without losing valid siblings', async () => {
    const bad = {name:'bad', file: (_ok, fail) => fail(new Error('denied'))};
    const entries = await discover([directory('root', [[file('.DS_Store'), file('._x'), bad, file('good')]])], options());
    assert.equal(entries.filter(r => r.state === 'skipped').length, 3);
    assert.equal(entries.filter(r => r.file).length, 1);
});
test('cancels even a pending filesystem callback', async () => {
    const controller = new AbortController();
    const pending = discover([{name:'slow', file() {}}], {...options(), signal:controller.signal});
    controller.abort();
    await assert.rejects(pending, {name:'AbortError'});
});
test('skips dotfiles, hidden directories and Windows housekeeping files', async () => {
    const hidden = name => ({name, isDirectory: true, createReader() {
        assert.fail('Hidden directories must not be read');
    }});
    const records = await discover([directory('root', [[
        file('.env'), file('.gitignore'), hidden('.git'), hidden('__MACOSX'),
        file('Thumbs.db'), file('Desktop.ini'), file('photo.jpg')
    ]])], options());
    assert.equal(records.filter(r => r.state === 'skipped').length, 6);
    assert.deepEqual(Array.from(records.filter(r => r.file), r => r.path), ['root/photo.jpg']);
});
test('folder picker also skips files within hidden directories', async () => {
    const roots = fromFiles([
        {name: 'config', size: 1, webkitRelativePath: 'root/.git/config'},
        {name: '.env', size: 1, webkitRelativePath: 'root/.env'},
        {name: 'photo.jpg', size: 1, webkitRelativePath: 'root/photo.jpg'}
    ]);
    const records = await discover(roots, options());
    assert.deepEqual(Array.from(records.filter(r => r.file), r => r.path), ['root/photo.jpg']);
});
test('skips Office locks, thumbnail caches, incomplete downloads and recycle-bin contents', async () => {
    const excluded = ['~$report.docx', 'EhThumbs.db', 'EHTHUMBS_VISTA.DB',
        'Thumbs.db:encryptable', 'video.crdownload', 'video.CRDOWNLOAD'];
    const retained = ['report.docx', 'backup.bak', 'data.db', 'work.tmp', 'notes~',
        'video.crdownload.txt', 'my-ehthumbs.db'];
    const recycle = {name: '$Recycle.Bin', isDirectory: true, createReader() {
        assert.fail('Recycle bin contents must not be read');
    }};
    const records = await discover([directory('root', [[
        ...excluded.map(file), recycle, ...retained.map(file)
    ]])], options());
    assert.equal(records.filter(r => r.state === 'skipped').length, excluded.length + 1);
    assert.deepEqual(Array.from(records.filter(r => r.file), r => r.file.name), retained);

    const picker = fromFiles([
        {name: 'deleted.txt', size: 1, webkitRelativePath: 'root/$RECYCLE.BIN/deleted.txt'},
        {name: '~$report.docx', size: 1, webkitRelativePath: 'root/~$report.docx'},
        {name: 'report.docx', size: 1, webkitRelativePath: 'root/report.docx'}
    ]);
    const picked = await discover(picker, options());
    assert.deepEqual(Array.from(picked.filter(r => r.file), r => r.path), ['root/report.docx']);
});
test('rejects traversal, absolute paths, excessive depth, controls and duplicate roots', async () => {
    for (const path of ['../x', '/x', 'a//b', 'a/./b', 'a\\b', 'a\0b', Array(34).fill('a').join('/')]) assert.equal(validPath(path), false, path);
    assert.equal(validPath('Vakantie/東京/foto.jpg'), true);
    await assert.rejects(discover([file('same'), file('same')], options()), /folderDuplicate/);
});
test('folder picker recovers hierarchy without flattening duplicate basenames', async () => {
    const roots = fromFiles([{name:'x.txt', size:1, webkitRelativePath:'root/a/x.txt'}, {name:'x.txt', size:2, webkitRelativePath:'root/b/x.txt'}]);
    const records = await discover(roots, options());
    assert.deepEqual(Array.from(records.filter(r=>r.file),r=>r.path), ['root/a/x.txt','root/b/x.txt']);
});

test('session manifest excludes skipped files and folders in flat imports', () => {
    const {manifest} = context.window.z_fileuploader_folders;
    const records = [
        {path: 'root', directory: true, state: 'queued'},
        {path: 'root/a', file: {size: 12, lastModified: 34}, state: 'queued'},
        {path: 'root/b', file: {size: 56}, state: 'skipped'}
    ];
    assert.equal(manifest(records, false).length, 1);
    assert.equal(manifest(records, true).length, 2);
    assert.equal(manifest(records, false)[0].modified, 34);
});

async function selectSession(choice, candidates) {
    const calls = [];
    context.document = {getElementById: () => ({open: false,
        querySelector: () => ({}), showModal() {},
        addEventListener(_event, callback) { this.returnValue = choice; callback(); }
    })};
    const call = async (operation, data) => {
        calls.push({operation, data});
        return operation === 'candidates' ? candidates : {import_id: 'new-session'};
    };
    const selection = {nested: true, is_published: false, records: [{path: 'root', directory: true, state: 'queued'}]};
    const result = await context.window.z_fileuploader_folders.session(selection, {subject_id: 123}, call);
    return {result, calls};
}

test('redrag after reload resumes a completed session without creating another', async () => {
    const {result, calls} = await selectSession('resume', [{import_id: 'saved-session', is_complete: true}]);
    assert.equal(result.import_id, 'saved-session');
    assert.equal(result.resume, true);
    assert.deepEqual(calls.map(c => c.operation), ['candidates']);
    assert.equal(calls[0].data.subject_id, 123);
});

test('starting another copy creates a new session and cancelling creates nothing', async () => {
    const candidates = [{import_id: 'saved-session', is_complete: false}];
    const fresh = await selectSession('new', candidates);
    assert.equal(fresh.result.import_id, 'new-session');
    assert.deepEqual(fresh.calls.map(c => c.operation), ['candidates', 'session']);
    const cancelled = await selectSession('', candidates);
    assert.equal(cancelled.result, null);
    assert.deepEqual(cancelled.calls.map(c => c.operation), ['candidates']);
});

test('unmatched folders start a new import without a resume prompt', async () => {
    const {result, calls} = await selectSession('', []);
    assert.equal(result.resume, false);
    assert.deepEqual(calls.map(c => c.operation), ['candidates', 'session']);
});

test('resume hashing terminates its worker on cancellation', async () => {
    let terminated = false;
    context.Worker = class { postMessage() {} terminate() { terminated = true; } };
    const abort = new AbortController();
    const promise = context.window.z_fileuploader_folders.hash({}, abort.signal);
    abort.abort();
    await assert.rejects(promise, {name: 'AbortError'});
    assert(terminated);
});
