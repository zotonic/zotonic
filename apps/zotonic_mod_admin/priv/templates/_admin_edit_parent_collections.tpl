{% with id.s.haspart as parents %}
    <div class="admin-parent-collections">
        {% for parent in parents %}
            {% if parent.is_visible and parent.is_a.collection %}
                <span class="text-muted">{_ Part of collection: _}</span>
                <a class="btn btn-default btn-xs" href="{% url admin_edit_rsc id=parent.id %}">{{ parent.title|default:parent.short_title }}</a>
            {% endif %}
        {% endfor %}
    </div>
{% endwith %}
