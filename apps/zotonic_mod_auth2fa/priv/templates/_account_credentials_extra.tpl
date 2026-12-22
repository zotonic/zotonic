{% if m.acl.is_allowed.use.mod_admin_identity or id == m.acl.user %}
    <div id="auth2fa">
        <h4>{_ Two-factor authentication _}</h4>
        {% if m.acl.is_read_only %}
            {% if m.auth2fa[id].is_totp_enabled %}{_ Enabled _}{% else %}{_ Not enabled _}{% endif %}
        {% else %}
            {% live template="_auth2fa_user_actions.tpl" id=id topic=["bridge", "origin", "model", "identity", "event", id, "#"] %}
        {% endif %}
    </div>
{% endif %}
