{% extends "admin_base.tpl" %}

{% block title %}{_ Sessions overview _}{% endblock %}

{% block content %}
    {% if m.acl.is_admin %}
        {% with m.rsc[q.id].id as user_id %}
            {% if user_id and m.identity[user_id].is_user %}
                <div class="admin-header">
                    <h2>{_ Sessions overview _}</h2>
                    <p>
                        <a href="{% url admin_edit_rsc id=user_id %}">{{ user_id.title }} (#{{ user_id }})</a>
                    </p>
                </div>
                {% include "_sessions_overview.tpl" session_user_id=user_id %}
            {% else %}
                <div class="alert alert-warning">{_ User not found. _}</div>
            {% endif %}
        {% endwith %}
    {% endif %}
{% endblock %}
