{% if id == m.acl.user and m.auth_passkey.can_manage %}
    {% include "_passkey_manage_link.tpl" %}
{% endif %}
{% if id != m.acl.user and m.auth_passkey.can_revoke[id] %}
    <p><a class="btn btn-danger" href="{% url passkey_revoke id=id %}">{_ Revoke all passkeys… _}</a></p>
{% endif %}
