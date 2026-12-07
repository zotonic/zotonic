{% if m.acl.use.mod_admin %}
    {% if show_status %}
        {% include "_admin_status_check.tpl" check_title=_"Document text extraction" check_template="_media_text_admin_status_alert.tpl" %}
    {% else %}
        {# No loading placeholder: healthy checks return no dashboard content. #}
        <div id="{{ #media_text_check }}" role="status" aria-live="polite"></div>
        {% wire type="load" action={update target=#media_text_check template="_media_text_admin_status_alert.tpl"} %}
    {% endif %}
{% endif %}
