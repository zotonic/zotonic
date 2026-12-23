{% if id == m.acl.user %}
    {% if m.auth_passkey.can_manage %}
        {% include "_passkey_manage_link.tpl" %}
    {% endif %}
{% elseif m.auth_passkey.can_revoke[id] %}
    <a id="{{ #revoke }}" class="btn btn-danger" href="{% url passkey_revoke id=id %}">{_ Revoke all passkeys… _}</a>
    {% wire id=#revoke action={dialog_open title=_"Revoke all passkeys" template="_dialog_passkey_revoke.tpl" target_id=id} %}
    {% wire name="passkey-revoked" action={dialog_close} action={remove target=#revoke} action={growl text=_"All passkeys have been revoked and the user has been signed out."} %}
    {% lib "js/zotonic.passkey.js" %}
{% endif %}
