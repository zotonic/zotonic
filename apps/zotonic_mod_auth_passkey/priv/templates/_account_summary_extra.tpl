{% if id == m.acl.user and m.auth_passkey.can_manage %}
    <p>{_ Passkeys _} {{ m.auth_passkey.list|length }}</p>
{% elseif m.auth_passkey.can_revoke[id] %}
    <p>{_ Passkeys registered _}</p>
{% endif %}
