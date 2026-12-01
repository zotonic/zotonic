{% if m.acl.is_admin %}
    {% if show_status %}
        {% include "_admin_status_check.tpl" check_title=_"Cloud file store" check_template="_filestore_health.tpl" %}
    {% else %}
        {# No loading placeholder: healthy checks return no dashboard content. #}
        <div id="{{ #filestore_check }}" role="status" aria-live="polite"></div>
        {% wire type="load" action={update target=#filestore_check template="_filestore_health.tpl"} %}
    {% endif %}
{% endif %}
