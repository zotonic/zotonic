{% if m.identity[id].user_info as info %}
    {% if info.username %}<p>{_ Username _} <strong>{{ info.username|escape }}</strong></p>{% endif %}
    {% if id == m.acl.user and m.modules.active.mod_auth_passkey and m.auth_passkey.passwordless %}
        <p>{_ No password is set. You can sign in with a passkey. _}</p>
    {% elseif info.is_expired %}
        <p class="text-warning">{_ The password has expired. _}</p>
    {% endif %}
{% endif %}
{% if id != 1 and id.is_editable and not m.acl.is_read_only and (m.acl.is_allowed.use.mod_admin_identity or id == m.acl.user) %}
    {% button class="btn btn-default account-password" action={dialog_set_username_password id=id on_delete={reload}} text=_"Set username / password" %}
{% elseif id == 1 %}
    <p>{_ The administrator password is set in the site configuration. _}</p>
{% endif %}
