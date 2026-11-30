{% overrules %}
{% msgctxt "media management" %}

{% block bodyattr %} {% inherit %} data-fileuploader="{}" data-fileuploader-folders {% endblock %}

{% block content %}
    {% include "_fileuploader_folder_picker.tpl" %}
    <p class="fileuploader-status" role="status" aria-live="polite"></p>
    {% inherit %}
    <div class="fileuploader-page-overlay">
        <span class="fileuploader-page-icon" aria-hidden="true">⇪</span>
        <h2>{_ Drop files to add them to Media _}</h2>
        <p>{_ Files upload immediately. Folders are reviewed before importing. _}</p>
        <p>{_ You can find and edit your uploads in Media. _}</p>
    </div>
{% endblock %}
