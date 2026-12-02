{% msgctxt "media management" %}
<dialog id="fileuploader-folder-dialog" class="fileuploader-folder-dialog" aria-labelledby="fileuploader-folder-title">
    <form method="dialog">
        <h3 id="fileuploader-folder-title">{_ Import folders _}</h3>
        <p role="status" aria-live="polite"></p>
        <p>{_ Review the files before uploading. Unreadable, unsupported and housekeeping files are skipped. _}</p>
        <div class="checkbox"><label><input type="checkbox" name="nested"> {_ Import as nested collections _}</label></div>
        <p class="help-block">{_ Each folder, including empty folders, becomes a collection. Otherwise the files are imported without creating collections. Existing collections are not merged. _}</p>
        <div class="checkbox"><label><input type="checkbox" name="published" {% if m.admin.rsc_dialog_is_published %}checked{% endif %}> {_ Published _}</label></div>
        <p class="help-block">{_ To include empty folders, drag the folder here. The folder picker only includes folders containing files. _}</p>
        <details><summary>{_ Files and folders _}</summary><ul class="fileuploader-folder-entries"></ul></details>
        <div class="modal-footer">
            <button type="submit" class="btn btn-default" value="cancel">{_ Cancel _}</button>
            <button type="submit" class="btn btn-primary" value="upload" disabled>{_ Upload _}</button>
        </div>
    </form>
</dialog>

<dialog id="fileuploader-resume-dialog" class="fileuploader-folder-dialog" aria-labelledby="fileuploader-resume-title">
    <form method="dialog">
        <h3 id="fileuploader-resume-title">{_ Resume previous import? _}</h3>
        <p>{_ A recent import matches these folders, files and import settings. Resume it to reuse files and collections already saved, or start a new import to create another copy. _}</p>
        <p data-import-complete hidden>{_ The previous import finished. Resuming will check the files and restore any missing connections. _}</p>
        <p class="help-block">{_ File contents are checked before reuse. Changed files are reported without replacing existing media. Imports can be resumed for 30 days after their last activity. _}</p>
        <div class="modal-footer">
            <button type="submit" class="btn btn-default" value="cancel">{_ Cancel _}</button>
            <button type="submit" class="btn btn-default" value="new">{_ Start new import _}</button>
            <button type="submit" class="btn btn-primary" value="resume">{_ Resume previous import _}</button>
        </div>
    </form>
</dialog>
