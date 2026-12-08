{% with id.s.haspart|is_visible|is_a:"collection" as parents %}
    {% if parents %}
    <div class="admin-parent-collections">
        <span class="text-muted">{% trans "Part of collection:" "Part of collections:" n=parents|length %}</span>
        {% for parent in parents %}
            <a class="btn btn-default btn-xs" href="{% url admin_edit_rsc id=parent.id %}">{{ parent.title|default:parent.short_title }}</a>
        {% endfor %}
    </div>
    {% endif %}
{% endwith %}
