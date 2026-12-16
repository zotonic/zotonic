<div class="{% if panel.view == `thumbnails` %}dashboard-thumbnails{% else %}dashboard-compact{% endif %}">
    {% for page in pages %}
        {% if page.is_visible %}
            <a href="{% url admin_edit_rsc id=page %}" {% if not page.is_published %}class="unpublished"{% endif %}>
                {% if panel.view == `thumbnails` %}
                    <span class="dashboard-preview">
                        {% if page.medium or page.depiction %}
                            {% image page mediaclass="admin-list-overview" alt="" %}
                        {% else %}
                            <span class="fa fa-file-o" aria-hidden="true"></span>
                        {% endif %}
                    </span>
                {% endif %}
                <span>{{ page.title|default:page.short_title|striptags|default:_"Untitled" }}</span>
            </a>
        {% endif %}
    {% endfor %}
</div>
