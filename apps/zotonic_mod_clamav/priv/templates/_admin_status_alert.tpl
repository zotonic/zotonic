{% if m.acl.use.mod_admin %}
    {% if show_status %}
        {% include "_admin_status_check.tpl" check_title=_"Virus scanner" check_template="_clamav_admin_status_alert.tpl" %}
    {% else %}
        {# No loading placeholder: healthy checks return no dashboard content. #}
        <div id="{{ #clamav_check }}" role="status" aria-live="polite"></div>
        {% wire type="load" action={update target=#clamav_check template="_clamav_admin_status_alert.tpl"} %}
    {% endif %}
{% endif %}
