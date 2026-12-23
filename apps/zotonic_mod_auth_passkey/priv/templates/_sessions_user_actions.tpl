{% if m.auth_passkey.can_manage %}
    <p>{% include "_passkey_manage_link.tpl" %}</p>
{% endif %}
