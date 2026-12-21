{% if m.identity[id].is_user %}
    {% with id == m.acl.user as is_self %}
        <span class="edit-user" title="{% if is_self %}{_ Your user account _}{% else %}{_ User account _}{% endif %}"
              {% if m.acl.is_allowed.use.mod_admin_identity or (is_self and id.is_editable) %}
                  data-edit-details="username-password"
              {% endif %}>
            <span class="fa fa-key" aria-hidden="true"></span>
            <span class="edit-user-label">{% if is_self %}{_ You _}{% else %}{_ User _}{% endif %}</span>
        </span>
    {% endwith %}
{% endif %}
