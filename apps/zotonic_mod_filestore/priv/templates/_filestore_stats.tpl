<div class="widget">
    <h3 class="widget-header">{_ Cloud File Store Statistics _}</h3>
    <div class="widget-content">
        <div id="{{ #filestore_statistics }}" role="status" aria-live="polite">
            <p><img src="{% lib_url "images/spinner.gif" %}" width="16" height="16" alt=""> {_ Loading… _}</p>
        </div>
        {% lazy target=#filestore_statistics template="_filestore_statistics.tpl" %}
    </div>
</div>
