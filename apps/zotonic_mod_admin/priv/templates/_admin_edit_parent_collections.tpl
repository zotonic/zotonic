{% with id.s.haspart|is_visible|is_a:"collection" as parents %}
    {% if parents %}
        <div class="admin-parent-collections">
            <span class="text-muted">{_ Part of collection: _}</span>
            {% for parent in parents %}
                <a class="btn btn-default btn-xs" href="{% url admin_edit_rsc id=parent.id %}">{{ parent.title|default:parent.short_title }}</a>
            {% endfor %}
        </div>
    {% endif %}
{% endwith %}
