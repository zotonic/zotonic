{% msgctxt "media management" %}
{% lib "css/fileuploader-admin.css" "js/z.fileuploader-folders.js" "js/z.fileuploader-admin.js" "js/z.fileuploader-editor.js" %}
<div id="fileuploader-messages" hidden
     data-close="{_ Close _}"
     data-folder-session-failed="{_ Could not open the import session. Please try selecting the folder again. _}"
     data-folder-file-changed="{_ This file differs from the previous import. Start a new import to save the changed file. _}"
     data-folder-hash-failed="{_ Could not verify this file. Retry to check it again. _}"
     data-folder-empty="{_ {filename} is empty and will be skipped. _}"
     data-folder-reading="{_ Reading folders… You can cancel before anything is uploaded. _}"
     data-folder-summary="{_ {files} files in {folders} folders · {size} · {skipped} skipped _}"
     data-folder-limit="{_ This folder import is too large. Choose fewer than 10,000 entries at a time. _}"
     data-folder-path="{_ A folder path is invalid or too deep. Use at most 32 levels. _}"
     data-folder-duplicate="{_ Two dropped entries have the same relative path. Import them separately. _}"
     data-folder-housekeeping="{_ Housekeeping file or folder _}"
     data-folder-unreadable="{_ Could not read this file or folder _}"
     data-skipped="{_ Skipped _}"
     data-folder-created="{_ Collection ready _}"
     data-folder-failed="{_ Could not create or connect this collection. Retry to continue. _}"
     data-folder-link-failed="{_ Saved in Media, but could not add to the collection. Retry to connect it. _}"
     data-folder-retry="{_ Retry failed imports _}"
     data-folder-finished="{_ Import finished. Saved files and collections have been kept. _}"
     data-folder-overall="{_ {done} of {total} import entries completed _}"
     data-editor-dependent="{% if m.fileuploader.editor_is_dependent %}true{% else %}false{% endif %}"
     data-editor-published="{% if m.admin.rsc_dialog_is_published %}true{% else %}false{% endif %}"
     data-not-inserted="{_ Saved in Media, but the insertion position is no longer available. Use Insert media to add it. _}"
     data-editor-uploading="{_ Uploading media to insert into your text… You can continue editing. _}"
     data-editor-finished="{_ Upload complete. Media has been inserted into your text. Save the page to keep your changes. _}"
     data-editor-no-position="{_ Drop files inside the text where you want to insert them. _}"
     data-editor-no-page="{_ Save this page before dropping media into the editor. _}"
     data-bytes="{_ bytes _}"
     data-max-size="{{ m.fileuploader.max_size }}"
     data-cancel="{_ Cancel remaining uploads _}"
     data-cancelled="{_ Cancelled _}"
     data-cancelled-summary="{_ Remaining uploads were cancelled. Files already saved have been kept. _}"
     data-oversized="{_ {filename} is too large. The maximum file size is {size}. _}"
     data-too-large="{_ This file exceeds the maximum upload size for your account. Choose a smaller file. _}"
     data-not-allowed="{_ This file type or size is not allowed for your account. _}"
     data-queued="{_ Waiting _}"
     data-processing="{_ Processing… _}"
     data-saved="{_ Saved _}"
     data-failed="{_ Upload failed _}"
     data-unattached="{_ Saved in Media, but could not attach. Use Add media item to connect it. _}"
     data-retry="{_ Retry failed files _}"
     data-refresh="{_ Refresh media list _}"
     data-transferring="{_ Uploading _}"
     data-summary="{_ {saved} of {total} files saved. _}"
     data-single="{_ Choose one file at a time for this upload. No files were uploaded. _}"
     data-folder="{_ Folders cannot be uploaded. Select the files inside the folder instead. _}"
     data-empty="{_ {filename} is empty. Choose a file with content. Folders cannot be uploaded. _}"
     data-accept="{_ {filename} has a file type that is not supported here. Choose a different file. _}"
     data-failure="{_ Upload failed. Please try again. _}"
     data-processing-failure="{_ Some files could not be processed. See the error messages. _}"
     data-finished="{_ Upload complete. Your files have been saved. _}"
     data-uploading="{_ Uploading and processing your files… Please keep this page open. _}"
     data-selected="{_ Ready to upload. Choose Upload file to save your selected file. _}"></div>

{% include "_fileuploader_folder_dialog.tpl" %}

<template id="fileuploader-replace-template" data-title="{_ Replace media file _}">
    <p>{_ Replace the current file with this upload? The resource and its existing text remain unless you choose to update them below. _}</p>
    {% include "_media_upload_metadata_options.tpl" %}
    <div class="modal-footer">
        <button type="button" class="btn btn-default" data-dismiss="modal" autofocus>{_ Cancel _}</button>
        <button type="button" class="btn btn-primary fileuploader-replace-confirm">{_ Replace file _}</button>
    </div>
</template>
