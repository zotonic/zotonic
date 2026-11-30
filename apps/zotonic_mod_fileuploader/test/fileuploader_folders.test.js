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
