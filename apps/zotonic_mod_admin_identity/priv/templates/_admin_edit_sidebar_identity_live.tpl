{% if m.identity[id].is_user %}
    {% if m.admin_identity.can_view_account[id] %}
        <div class="form-group">
            {% include "_account_summary.tpl" %}
            <a class="btn btn-default" data-account-link href="{% url admin_user_account id=id %}">{_ Manage account _}</a>
        </div>
    {% endif %}
{% elseif id != 1 and id.is_editable and m.acl.is_allowed.use.mod_admin_identity and not m.acl.is_read_only %}
    <div class="form-group">
        {% button class="btn btn-default" action={dialog_set_username_password id=id} text=_"Create account…" %}
    </div>
{% endif %}

{% include "_account_preference_fields.tpl" id=id %}
