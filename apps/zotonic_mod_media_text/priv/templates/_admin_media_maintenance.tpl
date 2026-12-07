{% if m.acl.use.mod_admin_config and not m.acl.is_read_only %}
{% compose "_admin_maintenance_action.tpl" title=_"Document text" description=_"Extract text from all existing PDF, Office, text and JSON files for search indexing. Existing extracted text is refreshed. This runs in the background and can take a long time on large sites." %}
    {% block action %}
        {% button class="btn btn-default" text=_"Extract document text" postback={extract_all} delegate=`mod_media_text` %}
    {% endblock %}
{% endcompose %}
{% endif %}
